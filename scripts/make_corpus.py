#!/usr/bin/env python3
"""Write the corpus: HDF5 files written by others, the way their users write them (szaghi/HDFor#4, step 4.1).

Usage: python3 scripts/make_corpus.py [--check] [--writers NAME,...] [--output DIR]

Each writer runs in a virtual environment of its own, with pinned versions (build/corpus_venvs/NAME, made when missing),
and writes its files into DIR/NAME (default build/corpus). The manifest, scripts/corpus.json, records for every file its
writer, the versions of the writer and of its HDF5 library, its size and its SHA-256. Without --check the manifest is
written anew from the files made; with --check the files are made in a scratch directory and compared with it, and the
exit status is 1 if one differs or is missing.

The writers: h5py on HDF5 1.14 and on HDF5 2.0, each by default and with libver='latest'; netCDF4-python (netCDF-4 and its
classic model, by the netCDF-C library); PyTables; VTK's VTKHDF writer; h5py with hdf5plugin (the filters of 4.3); Julia's
JLD2, in Docker. Timestamps are turned off where the writer allows it (h5py's track_times), so that a writer gives the same
bytes every time. A writer that cannot (`COMMITTED`) has its files kept in src/tests/files/corpus/NAME and copied: --check
compares those copies; --refresh --writers NAME writes them anew.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
MANIFEST = ROOT / "scripts" / "corpus.json"
VENVS = ROOT / "build" / "corpus_venvs"
KEPT = ROOT / "src" / "tests" / "files" / "corpus"
JULIA_IMAGE = "julia:1.11.7"
JLD2_VERSION = "0.6.3"
COMMITTED = {"vtk"}  # writers whose bytes differ run to run (vtkHDFWriter keeps a modification time): their files kept

H5PY = r'''
import json, sys
import h5py, numpy as np
out = sys.argv[1]

def group(parent, name):
    """A group without timestamps (h5py's create_group has no track_times)."""
    gcpl = h5py.h5p.create(h5py.h5p.GROUP_CREATE)
    gcpl.set_obj_track_times(False)
    h5py.h5g.create(parent.id, name.encode(), gcpl=gcpl)
    return parent[name]

def create(path, libver):
    """A file whose root group has no timestamps either (the file's creation properties)."""
    low = h5py.h5f.LIBVER_LATEST if libver == "latest" else h5py.h5f.LIBVER_EARLIEST
    fapl = h5py.h5p.create(h5py.h5p.FILE_ACCESS)
    fapl.set_libver_bounds(low, h5py.h5f.LIBVER_LATEST)
    fcpl = h5py.h5p.create(h5py.h5p.FILE_CREATE)
    fcpl.set_obj_track_times(False)
    return h5py.File(h5py.h5f.create(path.encode(), h5py.h5f.ACC_TRUNC, fcpl=fcpl, fapl=fapl))

def write(path, libver):
    with create(path, libver) as f:
        kw = dict(track_times=False)
        f.attrs["title"] = "the corpus of HDFor"
        f.attrs["version"] = np.int32(1)
        g = group(f, "fields")
        g.create_dataset("pressure", data=np.arange(24, dtype="<f8").reshape(2, 3, 4) * 0.5, **kw)
        g.create_dataset("cells", data=np.arange(12, dtype="<i4").reshape(3, 4) - 6, **kw)
        g.create_dataset("mask", data=np.arange(10) % 3 == 0, **kw)
        g.create_dataset("big_endian", data=np.arange(6, dtype=">f4"), **kw)
        g["pressure"].attrs["units"] = "Pa"
        c = group(f, "chunked")
        c.create_dataset("deflate", data=np.arange(4000, dtype="<f4").reshape(40, 100), chunks=(10, 25),
                         compression="gzip", compression_opts=4, shuffle=True, **kw)
        c.create_dataset("fletcher32", data=np.arange(1000, dtype="<i8"), chunks=(100,), fletcher32=True, **kw)
        grow = c.create_dataset("grows", shape=(0, 3), maxshape=(None, 3), chunks=(4, 3), dtype="<f8", **kw)
        grow.resize((10, 3))
        grow[...] = np.arange(30, dtype="<f8").reshape(10, 3)
        c.create_dataset("unwritten", shape=(5, 5), chunks=(2, 2), dtype="<i2", fillvalue=-1, **kw)
        # filtered, by each index of the chunks (with HDF5 2.0 and libver='latest', layout version 5)
        c.create_dataset("single_deflate", data=np.arange(60, dtype="<f8").reshape(6, 10), chunks=(6, 10),
                         compression="gzip", **kw)
        e = c.create_dataset("grows_deflate", shape=(0, 4), maxshape=(None, 4), chunks=(3, 4), dtype="<i4",
                             compression="gzip", **kw)
        e.resize((9, 4))
        e[...] = np.arange(36, dtype="<i4").reshape(9, 4)
        b = c.create_dataset("grows_both_deflate", shape=(0, 0), maxshape=(None, None), chunks=(2, 3), dtype="<f4",
                             compression="gzip", shuffle=True, **kw)
        b.resize((5, 7))
        b[...] = np.arange(35, dtype="<f4").reshape(5, 7) * 0.5
        t = group(f, "types")
        t.create_dataset("fixed_text", data=np.array([b"alpha", b"beta"], dtype="S8"), **kw)
        t.create_dataset("text", data=["one", "two", "three"], dtype=h5py.string_dtype(), **kw)
        t.create_dataset("compound", data=np.array([(1, 2.5), (3, 4.5)], dtype=[("id", "<i4"), ("value", "<f8")]), **kw)
        t.create_dataset("enum", data=np.array([0, 1, 2, 1], dtype="u1"),
                         dtype=h5py.enum_dtype({"red": 0, "green": 1, "blue": 2}, basetype="u1"), **kw)
        t.create_dataset("complex", data=np.array([1 + 2j, 3 - 4j], dtype="<c16"), **kw)
        t.create_dataset("scalar", data=np.float64(3.25), **kw)
        dcpl = h5py.h5p.create(h5py.h5p.DATASET_CREATE)  # compact: the data in the object header
        dcpl.set_layout(h5py.h5d.COMPACT)
        dcpl.set_obj_track_times(False)
        h5py.h5d.create(t.id, b"compact", h5py.h5t.STD_I32LE, h5py.h5s.create_simple((4,)), dcpl=dcpl).write(
            h5py.h5s.ALL, h5py.h5s.ALL, np.arange(4, dtype="<i4"))
        l = group(f, "links")
        l["soft"] = h5py.SoftLink("/fields/pressure")
        l["hard"] = f["fields/cells"]

write(out + "/default.h5", "earliest")
write(out + "/latest.h5", "latest")
print(json.dumps({"h5py": h5py.version.version, "hdf5": h5py.version.hdf5_version}))
'''

NETCDF = r'''
import json, sys
import netCDF4, numpy as np
out = sys.argv[1]

def write(path, fmt):
    with netCDF4.Dataset(path, "w", format=fmt) as d:
        d.title = "the corpus of HDFor"
        d.createDimension("time", None)
        d.createDimension("lat", 4)
        d.createDimension("lon", 5)
        lat = d.createVariable("lat", "f4", ("lat",))
        lat.units = "degrees_north"
        lat[:] = np.linspace(-45, 45, 4)
        lon = d.createVariable("lon", "f4", ("lon",))
        lon.units = "degrees_east"
        lon[:] = np.linspace(0, 80, 5)
        time = d.createVariable("time", "f8", ("time",))
        time.units = "days since 2000-01-01"
        time[:] = [0.0, 1.0, 2.0]
        t = d.createVariable("temperature", "f4", ("time", "lat", "lon"), zlib=True, complevel=4, shuffle=True,
                             fill_value=np.float32(-999.0))
        t.units = "K"
        t[:] = 273.15 + np.arange(60, dtype="f4").reshape(3, 4, 5) * 0.1
        n = d.createVariable("count", "i4", ("lat", "lon"))
        n[:] = np.arange(20, dtype="i4").reshape(4, 5)
        if fmt == "NETCDF4":
            s = d.createVariable("station", str, ("lat",))
            for i, name in enumerate(["north", "mid", "south", "pole"]):
                s[i] = name
            g = d.createGroup("forecast")
            g.createDimension("step", 2)
            v = g.createVariable("wind", "f8", ("step", "lat"))
            v[:] = np.arange(8, dtype="f8").reshape(2, 4)

write(out + "/netcdf4.nc", "NETCDF4")
write(out + "/netcdf4_classic.nc", "NETCDF4_CLASSIC")
print(json.dumps({"netCDF4": netCDF4.__version__, "netcdf": netCDF4.__netcdf4libversion__,
                  "hdf5": netCDF4.__hdf5libversion__}))
'''

PYTABLES = r'''
import json, sys
import tables, numpy as np
out = sys.argv[1]

class Particle(tables.IsDescription):
    name = tables.StringCol(8, pos=0)
    id = tables.Int32Col(pos=1)
    energy = tables.Float64Col(pos=2)

def write(path, filters):
    with tables.open_file(path, "w", title="the corpus of HDFor") as f:
        g = f.create_group("/", "run", "a run")
        table = f.create_table(g, "particles", Particle, "particles", filters=filters, track_times=False)
        row = table.row
        for i in range(20):
            row["name"] = f"p{i}"
            row["id"] = i
            row["energy"] = i * 1.5
            row.append()
        table.flush()
        f.create_array(g, "grid", np.arange(12, dtype="f8").reshape(3, 4), "an array", track_times=False)
        f.create_carray(g, "compressed", obj=np.arange(1000, dtype="i4").reshape(10, 100), filters=filters,
                        track_times=False)
        e = f.create_earray(g, "grows", tables.Float32Atom(), (0, 4), filters=filters, track_times=False)
        e.append(np.arange(12, dtype="f4").reshape(3, 4))
        e.append(np.arange(8, dtype="f4").reshape(2, 4))
        v = f.create_vlarray(g, "ragged", tables.Int16Atom(), track_times=False)
        for n in range(1, 5):
            v.append(np.arange(n, dtype="i2"))

write(out + "/pytables.h5", tables.Filters(complevel=5, complib="zlib", shuffle=True))
write(out + "/pytables_blosc.h5", tables.Filters(complevel=5, complib="blosc:lz4", shuffle=True))
print(json.dumps({"tables": tables.__version__, "hdf5": tables.hdf5_version}))
'''

VTK = r'''
import json, sys
import vtk
out = sys.argv[1]

image = vtk.vtkRTAnalyticSource()
image.SetWholeExtent(0, 7, 0, 5, 0, 3)
writer = vtk.vtkHDFWriter()
writer.SetInputConnection(image.GetOutputPort())
writer.SetFileName(out + "/image.vtkhdf")
writer.Write()

grid = vtk.vtkCellTypeSource()
grid.SetCellType(vtk.VTK_HEXAHEDRON)
grid.SetBlocksDimensions(3, 2, 2)
elevation = vtk.vtkElevationFilter()
elevation.SetInputConnection(grid.GetOutputPort())
writer = vtk.vtkHDFWriter()
writer.SetInputConnection(elevation.GetOutputPort())
writer.SetFileName(out + "/unstructured.vtkhdf")
writer.SetChunkSize(256)  # its default (25000 elements a chunk) makes a file of 1 MB for a few cells
writer.Write()
print(json.dumps({"vtk": vtk.vtkVersion.GetVTKVersion()}))
'''

FILTERS = r'''
import json, sys
import h5py, hdf5plugin, numpy as np
out = sys.argv[1]
data = (np.arange(4000, dtype="<f4").reshape(40, 100) * 0.25) % 97
ints = (np.arange(4000, dtype="<i4").reshape(40, 100) * 7) % 1000
fcpl = h5py.h5p.create(h5py.h5p.FILE_CREATE)
fcpl.set_obj_track_times(False)
with h5py.File(h5py.h5f.create((out + "/filters.h5").encode(), h5py.h5f.ACC_TRUNC, fcpl=fcpl)) as f:
    kw = dict(chunks=(10, 50), track_times=False)
    f.create_dataset("lzf", data=data, compression="lzf", **kw)
    if "szip" in h5py.filters.encode:
        f.create_dataset("szip", data=ints, compression="szip", compression_opts=("nn", 16), **kw)
    f.create_dataset("scaleoffset_int", data=ints, scaleoffset=0, **kw)
    f.create_dataset("scaleoffset_real", data=data, scaleoffset=2, **kw)
    f.create_dataset("zstd", data=data, **hdf5plugin.Zstd(clevel=5), **kw)
    f.create_dataset("blosc_lz4", data=data, **hdf5plugin.Blosc(cname="lz4", clevel=5), **kw)
    f.create_dataset("bitshuffle_lz4", data=data, **hdf5plugin.Bitshuffle(), **kw)
    # n-bit: 12 significant bits of a 16-bit integer, by the low-level API (h5py has no keyword for it)
    small = (np.arange(4000, dtype="<i2").reshape(40, 100) * 3) % 2048
    tid = h5py.h5t.STD_I16LE.copy()
    tid.set_precision(12)
    space = h5py.h5s.create_simple((40, 100))
    dcpl = h5py.h5p.create(h5py.h5p.DATASET_CREATE)
    dcpl.set_chunk((10, 50))
    dcpl.set_filter(h5py.h5z.FILTER_NBIT, h5py.h5z.FLAG_OPTIONAL)  # what H5Pset_nbit does
    dcpl.set_obj_track_times(False)
    dsid = h5py.h5d.create(f.id, b"nbit", tid, space, dcpl=dcpl)
    dsid.write(h5py.h5s.ALL, h5py.h5s.ALL, small)
print(json.dumps({"h5py": h5py.version.version, "hdf5": h5py.version.hdf5_version, "hdf5plugin": hdf5plugin.version,
                  "szip": "szip" in h5py.filters.encode}))
'''

JULIA = r'''
using Pkg
Pkg.activate(temp=true)
Pkg.add(name="JLD2", version="%s"; io=devnull)
using JLD2
jldopen("/out/jld2.jld2", "w") do f
    f["pressure"] = reshape(collect(0.0:0.5:11.5), 4, 3, 2)
    f["cells"] = reshape(collect(Int32, -6:5), 4, 3)
    f["name"] = "the corpus of HDFor"
    f["values"] = [1.5, 2.5, 3.5]
    g = JLD2.Group(f, "group")
    g["inner"] = collect(Int64, 1:10)
end
println("{\"julia\": \"$(VERSION)\", \"JLD2\": \"$(pkgversion(JLD2))\"}")
''' % JLD2_VERSION

WRITERS = {
    "h5py-3.11": (["h5py==3.11.0", "numpy<2.3"], H5PY),
    "h5py-3.16": (["h5py==3.16.0", "numpy==2.5.1"], H5PY),
    "netcdf4": (["netCDF4==1.7.6", "numpy==2.5.1"], NETCDF),
    "pytables": (["tables==3.11.1", "numpy==2.5.1"], PYTABLES),
    "vtk": (["vtk==9.7.3"], VTK),
    "filters": (["h5py==3.16.0", "hdf5plugin==7.1.0", "numpy==2.5.1"], FILTERS),
    "jld2": (None, JULIA),
}


def venv(name: str, requirements: list[str]) -> Path:
    """Return the Python of the writer's environment, made with its pinned packages if missing."""
    home = VENVS / name
    python = home / "bin" / "python"
    stamp = home / "requirements.txt"
    if not python.exists() or not stamp.exists() or stamp.read_text() != "\n".join(requirements):
        shutil.rmtree(home, ignore_errors=True)
        subprocess.run([sys.executable, "-m", "venv", str(home)], check=True)
        subprocess.run([str(python), "-m", "pip", "install", "-q", *requirements], check=True)
        stamp.write_text("\n".join(requirements))
    return python


def run_writer(name: str, directory: Path) -> dict[str, str]:
    """Write the files of a writer into directory; return the versions it reports."""
    requirements, script = WRITERS[name]
    directory.mkdir(parents=True, exist_ok=True)
    if requirements is None:  # Julia, in Docker
        result = subprocess.run(["docker", "run", "--rm", "-u", f"{os.getuid()}:{os.getgid()}", "-e", "JULIA_DEPOT_PATH=/tmp/depot",
                                 "-v", f"{directory}:/out", JULIA_IMAGE, "julia", "-e", script],
                                capture_output=True, text=True)
    else:
        result = subprocess.run([str(venv(name, requirements)), "-c", script, str(directory)],
                                capture_output=True, text=True)
    if result.returncode != 0:
        sys.exit(f"make_corpus: {name} failed:\n{result.stderr}")
    return json.loads(result.stdout.strip().splitlines()[-1])


def digest(path: Path) -> str:
    """Return the SHA-256 of a file."""
    return hashlib.sha256(path.read_bytes()).hexdigest()


def make(names: list[str], output: Path, refresh: bool = False) -> dict[str, dict]:
    """Write the corpus of the writers into output; return the manifest entries of its files. A writer whose files are
    committed copies them, or (refresh) writes them anew there first."""
    entries: dict[str, dict] = {}
    for name in names:
        target = output / name
        shutil.rmtree(target, ignore_errors=True)
        if name in COMMITTED and refresh:
            shutil.rmtree(KEPT / name, ignore_errors=True)
            versions = run_writer(name, KEPT / name)
            (KEPT / name / "versions.json").write_text(json.dumps(versions) + "\n")
        if name in COMMITTED:
            shutil.copytree(KEPT / name, target)
            versions = json.loads((KEPT / name / "versions.json").read_text())
            (target / "versions.json").unlink()
        else:
            versions = run_writer(name, target)
        for path in sorted(target.iterdir()):
            entries[f"{name}/{path.name}"] = {"writer": name, "versions": versions, "bytes": path.stat().st_size,
                                              "sha256": digest(path), "committed": name in COMMITTED}
        print(f"make_corpus: {name}: {len(list(target.iterdir()))} files, {versions}")
    return entries


def main() -> int:
    """Make the corpus, or check it against the manifest."""
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("--check", action="store_true", help="make the files in a scratch directory, compare digests")
    parser.add_argument("--writers", default=",".join(WRITERS), help="writers, separated by commas")
    parser.add_argument("--refresh", action="store_true", help="write anew the committed files of the writers named")
    parser.add_argument("--output", type=Path, default=ROOT / "build" / "corpus", help="where the files go")
    args = parser.parse_args()
    names = [n for n in args.writers.split(",") if n]
    unknown = [n for n in names if n not in WRITERS]
    if unknown:
        parser.error(f"unknown writers: {', '.join(unknown)}")
    if not args.check:
        entries = make(names, args.output, args.refresh)
        manifest = json.loads(MANIFEST.read_text()) if MANIFEST.exists() else {"files": {}}
        manifest["files"] = {k: v for k, v in manifest["files"].items() if v["writer"] not in names} | entries
        manifest["files"] = dict(sorted(manifest["files"].items()))
        MANIFEST.write_text(json.dumps(manifest, indent=1) + "\n")
        print(f"make_corpus: {len(entries)} files in {args.output}, manifest {MANIFEST.relative_to(ROOT)}")
        return 0
    manifest = json.loads(MANIFEST.read_text())["files"]
    with tempfile.TemporaryDirectory() as scratch:
        entries = make(names, Path(scratch))
    status = 0
    expected = {k: v for k, v in manifest.items() if v["writer"] in names}
    for key in sorted(set(expected) | set(entries)):
        if key not in entries:
            print(f"make_corpus: {key}: not made")
            status = 1
        elif key not in expected:
            print(f"make_corpus: {key}: not in the manifest")
            status = 1
        elif entries[key]["sha256"] != expected[key]["sha256"]:
            print(f"make_corpus: {key}: differs from the manifest")
            status = 1
    print(f"make_corpus: {len(entries)} files checked, {'the same as the manifest' if status == 0 else 'NOT the same'}")
    return status


if __name__ == "__main__":
    sys.exit(main())
