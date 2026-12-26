#!/usr/bin/env python3
"""Write the reference HDF5 files of the tests, src/tests/files/*.h5, and that of the documentation, with h5py.

Usage: build/judges/h5py-3.16/bin/python scripts/make_files.py [grow|ordered]   (the environment is made by
       scripts/judge.py; grow: only chunks_grow.h5; layout5: only chunks_layout5.h5 (by h5py-3.16, HDF5 2.0); scales: only scales.h5; virtual: only virtual.h5 and its other files; filters: only filters.h5
       (by build/corpus_venvs/filters/bin/python, which has hdf5plugin); ordered: only ordered.h5; vlen: only vlen.h5 and vlen_superblock0.h5; types: only the files of phase 3; pytables: only
       pytables.h5, by build/judges/tables/bin/python, which has PyTables)

One file for each bound of the file format (h5py's libver): superblocks 0, 2 and 3. All hold the same objects:

- /kinds/le, /kinds/be: a dataset for each kind and rank 0 to 7, <KIND>_<rank>, in either byte order;
- /groups/n1, n8, n9, n1000: groups of that many links, all to one dataset, l0000...;
- /nest/a/b/c/deep, soft links in /links;
- /text: fixed-length text, scalar and array, with the three paddings;
- /layout: compact, never written (its fill value), null and empty datasets;
- /attributes: attributes of each kind; /many_attributes: 40 of them, one above 4 kB (dense storage);
- /outside: what HDFor refuses by name.

The element i (counted from 0, last C dimension fastest) of an integer dataset is mod(7*i + 3, 100) - 50, of a real one
i/2 - 3: the Fortran tests compute the same values. The shape of rank r is the first r of 2, 3, 4, 2, 1, 3, 2.
"""

from __future__ import annotations

import struct
from pathlib import Path

import h5py
import numpy as np

FILES = Path(__file__).resolve().parent.parent / "src" / "tests" / "files"
DIMS = (2, 3, 4, 2, 1, 3, 2)
KINDS = {"R8P": "f8", "R4P": "f4", "I8P": "i8", "I4P": "i4", "I2P": "i2", "I1P": "i1"}
BOUNDS = {
    "superblock0": ("earliest", "v108"),
    "superblock2": ("v108", "v108"),
    "superblock3": ("v114", "v114"),
}


def values(kind: str, shape: tuple[int, ...], order: str = "<") -> np.ndarray:
    """Return the test values of a kind and shape in a byte order."""
    i = np.arange(int(np.prod(shape, dtype=int)))
    v = i / 2 - 3 if kind.startswith("R") else np.mod(7 * i + 3, 100) - 50
    return v.reshape(shape).astype(order + KINDS[kind])


def text(strings: list[str] | str, length: int, pad: int) -> tuple[h5py.h5t.TypeID, np.ndarray]:
    """Return the HDF5 type of fixed-length text with a padding, and the bytes to write."""
    t = h5py.h5t.C_S1.copy()
    t.set_size(length)
    t.set_strpad(pad)
    fill = b" " if pad == h5py.h5t.STR_SPACEPAD else b"\0"
    raw = np.array([s.encode().ljust(length, fill) for s in ([strings] if isinstance(strings, str) else strings)])
    return t, raw.astype(f"S{length}")


def write_text(group: h5py.Group, name: str, strings: list[str] | str, length: int, pad: int) -> None:
    """Write a dataset of fixed-length text."""
    t, raw = text(strings, length, pad)
    space = h5py.h5s.create(h5py.h5s.SCALAR) if isinstance(strings, str) else h5py.h5s.create_simple((len(strings),))
    d = h5py.h5d.create(group.id, name.encode(), t, space)
    d.write(h5py.h5s.ALL, h5py.h5s.ALL, raw if not isinstance(strings, str) else raw.reshape(()), mtype=t)


def fill(f: h5py.File) -> None:
    """Write the objects of a reference file."""
    for order, name in (("<", "le"), (">", "be")):
        g = f.create_group(f"kinds/{name}")
        for kind in KINDS:
            for rank in range(8):
                g.create_dataset(f"{kind}_{rank}", data=values(kind, DIMS[:rank], order), dtype=order + KINDS[kind])
    target = f.create_dataset("groups/target", data=values("I4P", (3,)))
    for n in (1, 8, 9, 1000):
        g = f.create_group(f"groups/n{n}")
        for i in range(n):
            g[f"l{i:04d}"] = target
    f.create_dataset("nest/a/b/c/deep", data=values("R8P", (2,)))
    f.create_group("nest/empty")
    f["links/absolute"] = h5py.SoftLink("/nest/a/b/c/deep")
    f["links/relative"] = h5py.SoftLink("absolute")
    f["links/group"] = h5py.SoftLink("/nest/a")
    f["links/dangling"] = h5py.SoftLink("/not/here")
    f["links/loop"] = h5py.SoftLink("/links/loop")
    g = f.create_group("text")
    write_text(g, "scalar_null", "pressure", 12, h5py.h5t.STR_NULLPAD)
    write_text(g, "scalar_space", "pressure", 12, h5py.h5t.STR_SPACEPAD)
    write_text(g, "scalar_term", "pressure", 12, h5py.h5t.STR_NULLTERM)
    write_text(g, "array", ["r", "ru", "rv", "rw", "rE"], 4, h5py.h5t.STR_NULLPAD)
    g = f.create_group("layout")
    plist = h5py.h5p.create(h5py.h5p.DATASET_CREATE)
    plist.set_layout(h5py.h5d.COMPACT)
    d = h5py.h5d.create(g.id, b"compact", h5py.h5t.IEEE_F64LE, h5py.h5s.create_simple((2, 3)), plist)
    d.write(h5py.h5s.ALL, h5py.h5s.ALL, values("R8P", (2, 3)))
    g.create_dataset("never_written", shape=(2, 3), dtype="<i4", fillvalue=-7)
    g.create_dataset("never_written_zero", shape=(2, 3), dtype="<f8")
    g.create_dataset("null", data=h5py.Empty("<f8"))
    g.create_dataset("empty", shape=(0, 3), dtype="<f8")
    g = f.create_group("attributes")
    for kind in KINDS:
        g.attrs.create(f"{kind}_0", values(kind, ()), dtype="<" + KINDS[kind])
        g.attrs.create(f"{kind}_2", values(kind, (2, 3), ">"), dtype=">" + KINDS[kind])
    g.attrs["text"] = np.bytes_("kg/m3")
    d = f.create_dataset("many_attributes", data=values("I4P", (3,)))
    for i in range(40):
        d.attrs.create(f"a{i:02d}", values("I4P", (i + 1,)), dtype="<i4")
    if f.libver[1] != "v108":
        d.attrs.create("large", values("R8P", (600,)), dtype="<f8")
    outside = f.create_group("outside")
    outside.create_dataset("text_variable", data="a string of variable length")
    outside.create_dataset("compound", data=np.zeros(2, dtype=[("a", "<i4"), ("b", "<f8")]))
    outside.create_dataset("unsigned", data=np.arange(3, dtype="<u4"))
    outside.create_dataset("half", data=np.arange(3, dtype="<f2"))
    outside.create_dataset("boolean", data=np.array([True, False]))
    if f.libver[1] != "v108":
        layout = h5py.VirtualLayout(shape=(3,), dtype="<i4")
        layout[:] = h5py.VirtualSource(".", "groups/target", shape=(3,))
        outside.create_virtual_dataset("virtual", layout)


def fill_chunks(f: h5py.File) -> None:
    """Write datasets in chunks: each index of the format of the file, each filter, edges, chunks never written."""
    filters = {
        "plain": {},
        "shuffle": {"shuffle": True},
        "deflate": {"compression": "gzip", "compression_opts": 4},
        "fletcher": {"fletcher32": True},
        "all": {"shuffle": True, "compression": "gzip", "compression_opts": 9, "fletcher32": True},
    }
    for name, options in filters.items():
        g = f.create_group(name)
        for kind in KINDS:
            g.create_dataset(f"{kind}_2", data=values(kind, (10, 7)), dtype="<" + KINDS[kind], chunks=(4, 3), **options)
        g.create_dataset("R8P_1", data=values("R8P", (11,)), chunks=(4,), **options)
        g.create_dataset("R8P_3", data=values("R8P", (5, 4, 6)), chunks=(2, 3, 4), **options)
        g.create_dataset("R4P_7", data=values("R4P", DIMS), dtype="<f4", chunks=(1, 2, 3, 2, 1, 2, 1), **options)
        g.create_dataset("one_chunk", data=values("I4P", (6, 5)), dtype="<i4", chunks=(6, 5), **options)
        g.create_dataset("big_endian", data=values("I4P", (10, 7), ">"), dtype=">i4", chunks=(4, 3), **options)
        d = g.create_dataset("holes", shape=(10, 7), dtype="<i4", chunks=(4, 3), fillvalue=-7, **options)
        d[4:8, 3:6] = values("I4P", (4, 3))
        g.create_dataset("nothing", shape=(10, 7), dtype="<i4", chunks=(4, 3), fillvalue=-7, **options)
        if name in ("plain", "all"):  # more chunks than a page of a fixed array holds
            d = g.create_dataset("many", shape=(3000,), dtype="<i2", chunks=(2,), **options)
            d[:1000] = values("I2P", (1000,))
            d[2500:] = values("I2P", (500,))
        texts = np.array([[f"t{i}{j}" for j in range(3)] for i in range(5)], dtype="S4").reshape(15)
        g.create_dataset("text", data=texts, chunks=(4,), **options)
    plist = h5py.h5p.create(h5py.h5p.DATASET_CREATE)
    plist.set_chunk((4, 3))
    plist.set_alloc_time(h5py.h5d.ALLOC_TIME_EARLY)
    space = h5py.h5s.create_simple((10, 7))
    d = h5py.h5d.create(f["plain"].id, b"early", h5py.h5t.STD_I32LE, space, plist)
    d.write(h5py.h5s.ALL, h5py.h5s.ALL, values("I4P", (10, 7)))
    g = f.create_group("refused")
    g.create_dataset("lzf", data=values("I4P", (10, 7)), chunks=(4, 3), compression="lzf")
    g.create_dataset("scaleoffset", data=values("I4P", (10, 7)), chunks=(4, 3), scaleoffset=0)
    if f.libver[1] != "v108":
        g.create_dataset("grows_one_way", data=values("I4P", (10, 7)), chunks=(4, 3), maxshape=(None, 7))
        g.create_dataset("grows_both_ways", data=values("I4P", (10, 7)), chunks=(4, 3), maxshape=(None, None))
    else:  # in the older formats a dataset that can grow has the same index as the others
        f.create_dataset("grows", data=values("I4P", (10, 7)), chunks=(4, 3), maxshape=(None, None))


def fill_limits(f: h5py.File) -> None:
    """Write datasets that can grow up to a limit: the index of their chunks has room for all they can have."""
    data = values("I4P", (10, 7))
    f.create_dataset("array", data=data, dtype="<i4", chunks=(4, 3), maxshape=(25, 20))
    f.create_dataset("filtered", data=data, dtype="<i4", chunks=(4, 3), maxshape=(25, 20), compression="gzip")
    f.create_dataset("pages", data=data, dtype="<i4", chunks=(4, 3), maxshape=(40, 1000))
    texts = np.array([[f"t{i}{j}" for j in range(3)] for i in range(5)], dtype="S4").reshape(15)
    f.create_dataset("text", data=texts, chunks=(4,), maxshape=(50,))
    plist = h5py.h5p.create(h5py.h5p.DATASET_CREATE)
    plist.set_chunk((4, 3))
    plist.set_alloc_time(h5py.h5d.ALLOC_TIME_EARLY)
    space = h5py.h5s.create_simple((10, 7), (25, 20))
    d = h5py.h5d.create(f.id, b"early", h5py.h5t.STD_I32LE, space, plist)
    d.write(h5py.h5s.ALL, h5py.h5s.ALL, data)


def old_shared_file() -> None:
    """Write a file with a dataset whose datatype is an object, told in version 1: no library since HDF5 1.4 writes it.

    h5py writes the file, then the header of the dataset is written again, at the end, with the old message.
    """
    path = FILES / "shared_version1.h5"
    with h5py.File(path, "w", libver=("earliest", "v108")) as f:
        f["kind"] = np.dtype("<i4")
        f.create_dataset("numbers", data=values("I4P", (5,)), dtype=f["kind"])
        kind, old = (h5py.h5o.get_info(f[n].id).addr for n in ("kind", "numbers"))
        data = f["numbers"].id.get_offset()
    raw = bytearray(path.read_bytes())
    raw += bytes(-len(raw) % 8)
    messages = [
        (1, 0, struct.pack("<BBB5xQ", 1, 1, 0, 5)),
        (3, 2, struct.pack("<BB6xQQ", 1, 0, 0, kind)),
        (5, 1, struct.pack("<BBBB4x", 2, 1, 2, 0)),
        (8, 0, struct.pack("<BBQQ6x", 3, 1, data, 20)),
    ]
    body = b"".join(struct.pack("<HHB3x", number, len(m), flags) + m for number, flags, m in messages)
    new = len(raw)
    raw += struct.pack("<BBHII4x", 1, 0, len(messages), 1, len(body)) + body
    at = [i for i in range(0, new, 8) if raw[i : i + 8] == struct.pack("<Q", old)]
    assert len(at) == 1, "the address of the dataset is in its group only"
    raw[at[0] : at[0] + 8] = struct.pack("<Q", new)
    raw[40:48] = struct.pack("<Q", len(raw))  # end of the file
    path.write_bytes(raw)


def documentation_file() -> None:
    """Write the file that the examples of the documentation read, docs/examples/data/flow.h5."""
    path = FILES.parents[2] / "docs" / "examples" / "data" / "flow.h5"
    with h5py.File(path, "w", libver=("v108", "v108")) as f:
        f.attrs.create("time", 0.25, dtype="<f8")
        f.attrs["case"] = np.bytes_("channel")
        x, y = np.linspace(0.0, 1.0, 5), np.linspace(0.0, 0.5, 3)
        f["mesh/x"], f["mesh/y"] = x, y
        f.create_dataset("fields/pressure", data=101325.0 + 10.0 * x[None, :] + y[:, None], dtype="<f8")
        f.create_dataset("fields/cell", data=np.arange(15).reshape(3, 5), dtype="<i4")
        f["fields/pressure"].attrs["unit"] = np.bytes_("Pa")


def python_file() -> None:
    """Write what a Python user writes without thinking of Fortran, docs/examples/data/from_python.h5."""
    with h5py.File(FILES.parents[2] / "docs" / "examples" / "data" / "from_python.h5", "w") as f:
        f["temperature"] = np.arange(6.0).reshape(2, 3)
        f["temperature"].attrs["unit"] = np.bytes_("K")
        f["temperature"].attrs["note"] = "a Python string"
        f["cells"] = np.arange(4, dtype="i4")
        f["mask"] = np.array([True, False])
        f["count"] = np.arange(3, dtype="u4")


def cells_file() -> None:
    """Write the file of a mesh that the guide's pages on kinds read, docs/examples/data/cells.h5, as a Python user writes it:
    VTK's cell types in uint8, an enumeration of materials, booleans, complex modes, single precision, int64 counts, a
    table of particles, the nodes of each cell as sequences, references to datasets and to a box of one."""
    with h5py.File(FILES.parents[2] / "docs" / "examples" / "data" / "cells.h5", "w") as f:
        f["cells/types"] = np.array([10, 12] * 500, dtype="u1")
        material = h5py.enum_dtype({"WATER": 0, "ROCK": 1, "AIR": 2}, basetype="i1")
        f.create_dataset("cells/material", data=np.arange(1000, dtype="i1") % 3, dtype=material)
        f["cells/is_wet"] = np.arange(500) % 2 == 0
        f["spectrum/modes"] = np.exp(1j * np.arange(64) * np.pi / 32)
        f["pressure_single"] = np.linspace(1.0e5, 1.1e5, 100, dtype="f4")
        f["counts"] = np.array([7, 70, 700], dtype="i8")
        rows = np.zeros(4, dtype=[("id", "<i4"), ("energy", "<f8"), ("name", "S8"),
                                  ("pos", [("x", "<f4"), ("y", "<f4")]), ("v", "<f8", (3,))])
        rows["id"] = [10, 20, 30, 40]
        rows["energy"] = [0.5, 1.5, 2.5, 3.5]
        rows["name"] = [b"alpha", b"beta", b"gamma", b"delta"]
        rows["pos"]["x"] = [1, 2, 3, 4]
        rows["pos"]["y"] = [-1, -2, -3, -4]
        rows["v"] = np.arange(12).reshape(4, 3)
        f["particles"] = rows
        nodes = f.create_dataset("cells/nodes", (2,), dtype=h5py.vlen_dtype(np.dtype("i4")))
        nodes[0] = np.array([1, 2, 3], dtype="i4")
        nodes[1] = np.array([2, 3, 4, 5], dtype="i4")
        f["fields/pressure"] = np.ones((30, 30))
        f["fields/density"] = np.ones((30, 30))
        f.create_dataset("selected", data=[f["fields/pressure"].ref, f["fields/density"].ref], dtype=h5py.ref_dtype)
        probes = f.create_dataset("probes", (1,), dtype=h5py.regionref_dtype)
        probes[0] = f["fields/pressure"].regionref[19:24, 9:14]


def fill_grow(f: h5py.File) -> None:
    """Write datasets that can grow without limit, in the newer format: an extensible array lists the chunks of those
    that grow one way, a version 2 B-tree those that grow more ways. Every kind, without and with filters; the array
    with its unlimited dimension the slowest and not (its coordinates swizzled); enough chunks for the array's super
    blocks and its paged data blocks, and for a B-tree two levels deep; holes; a dataset grown one row at a time."""
    filters = {
        "plain": {},
        "deflate": {"compression": "gzip", "compression_opts": 4},
        "all": {"shuffle": True, "compression": "gzip", "compression_opts": 9, "fletcher32": True},
    }
    for index, maxshape in (("earray", (None, 7)), ("btree2", (None, None))):
        for name, options in filters.items():
            g = f.create_group(f"{index}/{name}")
            for kind in KINDS:
                g.create_dataset(f"{kind}_2", data=values(kind, (10, 7)), dtype="<" + KINDS[kind], chunks=(4, 3),
                                 maxshape=maxshape, **options)
            g.create_dataset("R8P_3", data=values("R8P", (5, 4, 6)), chunks=(2, 3, 4), maxshape=(None,) + (
                (4, 6) if index == "earray" else (None, None)), **options)
            d = g.create_dataset("holes", shape=(10, 7), dtype="<i4", chunks=(4, 3), maxshape=maxshape, fillvalue=-7,
                                 **options)
            d[4:8, 3:6] = values("I4P", (4, 3))
            d = g.create_dataset("grown", shape=(0, 7), dtype="<i4", chunks=(4, 3), maxshape=(None, 7 if index ==
                                 "earray" else None), **options)
            data = values("I4P", (10, 7))
            for row in range(10):  # one row at a time, as a time series
                d.resize((row + 1, 7))
                d[row, :] = data[row, :]
    for name, options in filters.items():
        g = f[f"earray/{name}"]
        g.create_dataset("swizzled", data=values("I4P", (10, 7)), dtype="<i4", chunks=(4, 3), maxshape=(10, None),
                         **options)
    n = 140000  # past 131056 chunks of one element the data blocks of the array are paged
    d = f["earray/plain"].create_dataset("long", shape=(n,), dtype="<i1", chunks=(1,), maxshape=(None,), fillvalue=-7)
    d[: n - 6000] = values("I1P", (n - 6000,))  # the last pages are never written
    d = f["earray/deflate"].create_dataset("long", shape=(20000,), dtype="<i1", chunks=(1,), maxshape=(None,),
                                           compression="gzip")
    d[:] = values("I1P", (20000,))
    d = f["btree2/plain"].create_dataset("deep", shape=(300, 300), dtype="<i1", chunks=(2, 2), maxshape=(None, None))
    d[:] = values("I1P", (300, 300))


def grow_file() -> None:
    """Write the reference file of the datasets that grow, alone: the other files stay as they are."""
    with h5py.File(FILES / "chunks_grow.h5", "w", libver=BOUNDS["superblock3"]) as f:
        fill_grow(f)


ORDER = ["zeta", "alpha", "mu", "beta", "omega", "delta"]  # names made in this order: not that of the names


def fill_ordered(f: h5py.File) -> None:
    """Groups that keep the order their links are made in: compact (6 links) and dense (40), and one that does not."""
    compact = f.create_group("compact", track_order=True)
    for i, name in enumerate(ORDER):
        compact.create_dataset(name, data=np.int32(i))
    compact["soft"] = h5py.SoftLink("/compact/alpha")
    dense = f.create_group("dense", track_order=True)
    for i in range(40):
        dense.create_dataset(f"n{(37 * i) % 40:02d}", data=np.int32(i))  # made in an order that is not that of the names
    f.create_group("plain", track_order=False).create_dataset("x", data=np.int32(0))


VLEN_WORDS = ["alpha", "", "a longer text, with spaces", "caf\u00e9", "x" * 5000]  # empty, UTF-8, one above 4 kB


def fill_vlen(f: h5py.File) -> None:
    """Variable-length text, as h5py writes Python str: attributes, datasets of every shape, chunked and compressed."""
    text = h5py.string_dtype()
    f.attrs["title"] = "a file of variable-length text"
    f.attrs["empty"] = ""
    f.attrs.create("words", VLEN_WORDS[:4], dtype=text)
    f.create_dataset("scalar", data="one text", dtype=text)
    f.create_dataset("words", data=VLEN_WORDS, dtype=text)
    f.create_dataset("table", data=[["a", "bb", "ccc"], ["dddd", "", "f"]], dtype=text)
    f.create_dataset("many", data=[f"text {i}" for i in range(3000)], dtype=text)  # more than one collection of the heap
    f.create_dataset("packed", data=[f"row {i}" for i in range(500)], dtype=text, chunks=(64,), compression="gzip")
    f.create_dataset("never_written", shape=(3,), dtype=text)
    f.create_dataset("ascii", data=[b"plain", b"bytes"], dtype=h5py.string_dtype("ascii"))
    f["words"].attrs["note"] = "an attribute of a dataset"


def vlen_file() -> None:
    """Write the reference file of variable-length text, alone: the other files stay as they are."""
    with h5py.File(FILES / "vlen.h5", "w", libver=BOUNDS["superblock3"]) as f:
        fill_vlen(f)
    with h5py.File(FILES / "vlen_superblock0.h5", "w", libver=BOUNDS["superblock0"]) as f:
        fill_vlen(f)


def fill_unsigned(f: h5py.File) -> None:
    """Unsigned integers of 1 to 8 bytes, as NumPy writes them: both byte orders, the largest values, one of 8 bytes above
    the largest signed one; chunked and compressed; an attribute."""
    for n in (1, 2, 4, 8):
        top = 2 ** (8 * n) - 1
        data = [0, 1, 2 ** (8 * n - 1) - 1, top] if n < 8 else [0, 1, 2**63 - 1]
        f.create_dataset(f"u{n}", data=np.array(data, dtype=f"<u{n}"))
        f.create_dataset(f"u{n}_be", data=np.array(data, dtype=f">u{n}"))
        f.attrs.create(f"u{n}", np.array(data, dtype=f"<u{n}"))
    f.create_dataset("u8_big", data=np.array([1, 2**63, 2**64 - 1], dtype="<u8"))
    f.create_dataset("u2_table", data=np.arange(60000, 60006, dtype="<u2").reshape(2, 3), chunks=(1, 3), compression="gzip")


def untimed() -> h5py.h5p.PropDCID:
    """Return the properties of a dataset made by the low-level API without the times of its making, as h5py's own: the
    same script writes the same bytes."""
    dcpl = h5py.h5p.create(h5py.h5p.DATASET_CREATE)
    dcpl.set_obj_track_times(False)
    return dcpl


def fill_enums(f: h5py.File) -> None:
    """Enumerations of every base, as h5py writes them; booleans; bitfields."""
    f.create_dataset("bool", data=np.array([True, False, True]))
    f.attrs["flag"] = np.bool_(True)
    colors = h5py.enum_dtype({"RED": 0, "GREEN": 1, "BLUE": 2}, basetype="u1")
    f.create_dataset("colors", data=np.array([2, 0, 1, 1], dtype="u1"), dtype=colors)
    levels = h5py.enum_dtype({"LOW": -5, "MIDDLE": 0, "HIGH": 300}, basetype=">i2")
    f.create_dataset("levels_be", data=np.array([[-5, 0, 300], [300, 300, -5]], dtype=">i2"), dtype=levels)
    wide = h5py.enum_dtype({"A_RATHER_LONG_NAME_OF_A_MEMBER": 2**40, "SHORT": -1}, basetype="i8")
    f.create_dataset("wide", data=np.array([-1, 2**40], dtype="i8"), dtype=wide)
    f.attrs.create("colors", np.array([1, 2], dtype="u1"), dtype=colors)
    for name, kind in (("bits8", h5py.h5t.STD_B8LE), ("bits16_be", h5py.h5t.STD_B16BE), ("bits32", h5py.h5t.STD_B32LE)):
        width = kind.get_size()
        order = ">" if name.endswith("_be") else "<"
        data = np.array([0, 1, 2 ** (8 * width) - 1], dtype=f"{order}u{width}")
        d = h5py.h5d.create(f.id, name.encode(), kind, h5py.h5s.create_simple((3,)), dcpl=untimed())
        d.write(h5py.h5s.ALL, h5py.h5s.ALL, data, mtype=kind)  # the bits as they are


def quad_bits(sign: int, exponent: int, mantissa: int) -> bytes:
    """Return the 16 bytes, little-endian, of an IEEE binary128 real: its sign, its exponent (unbiased; 16384 for an infinity,
    -16383 for zero) and the 112 bits of its mantissa."""
    return ((sign << 127) | ((exponent + 16383) << 112) | mantissa).to_bytes(16, "little")


def fill_reals(f: h5py.File) -> None:
    """Reals of 2 bytes as NumPy writes them, both byte orders; reals of 16 bytes (IEEE binary128), which NumPy has not:
    their bytes are made here, their type told to the library."""
    half = np.array([0, 1.5, -2.25, 65504, 2.0**-24, np.inf, np.nan])
    f.create_dataset("half", data=half.astype("<f2"))
    f.create_dataset("half_be", data=half.astype(">f2"))
    f.attrs.create("half", np.array([0.5, -0.5], dtype="<f2"))
    quad = h5py.h5t.IEEE_F64LE.copy()
    quad.set_size(16)
    quad.set_precision(128)
    quad.set_fields(127, 112, 15, 0, 112)
    quad.set_ebias(16383)
    values = [
        quad_bits(0, 0, 1 << 111),  # 1.5
        quad_bits(1, 1, 1 << 109),  # -2.25
        quad_bits(0, 0, 1 << 12),  # 1 + 2**-100: rounded to 1 in 8 bytes
        quad_bits(0, -1000, 0),  # 2**-1000
        quad_bits(0, -16383, 0),  # 0
        quad_bits(1, 16384, 0),  # -infinity
    ]
    for name, order in (("quad", "little"), ("quad_be", "big")):
        kind = quad.copy()
        if order == "big":
            kind.set_order(h5py.h5t.ORDER_BE)
        raw = b"".join(v if order == "little" else v[::-1] for v in values)
        d = h5py.h5d.create(f.id, name.encode(), kind, h5py.h5s.create_simple((len(values),)), dcpl=untimed())
        d.write(h5py.h5s.ALL, h5py.h5s.ALL, np.frombuffer(raw, dtype="V16"), mtype=kind)
    d = h5py.h5d.create(f.id, b"quad_big", quad, h5py.h5s.create_simple((1,)), dcpl=untimed())
    d.write(h5py.h5s.ALL, h5py.h5s.ALL, np.frombuffer(quad_bits(0, 2000, 0), dtype="V16"), mtype=quad)  # 2**2000


def fill_complex(f: h5py.File) -> None:
    """Complex numbers as h5py writes them: a compound of two reals r and i (also named real and imag)."""
    values = np.array([1 + 2j, 3 - 4j, -0.5 + 0.25j])
    f.create_dataset("c8", data=values.astype("<c8"))
    f.create_dataset("c16", data=values.astype("<c16"))
    f.create_dataset("c16_be", data=values.astype(">c16"))
    table = (np.arange(6) + 1j * np.arange(6, 12)).reshape(2, 3)
    f.create_dataset("c16_table", data=table, chunks=(1, 3), compression="gzip")
    f.attrs.create("c8", values[:2].astype("<c8"))
    config = h5py.get_config()
    names = config.complex_names
    config.complex_names = ("real", "imag")
    f.create_dataset("c16_named", data=values.astype("<c16"))
    config.complex_names = names


def fill_complex_class(f: h5py.File) -> None:
    """Complex numbers in HDF5 2.0's own class (its datatype message of version 5: only the newest format holds it)."""
    values = np.array([1 + 2j, 3 - 4j, -0.5 + 0.25j])
    for name, kind, dtype in (("complex_f4", h5py.h5t.COMPLEX_IEEE_F32LE, "<c8"), ("complex_f8", h5py.h5t.COMPLEX_IEEE_F64LE, "<c16")):
        d = h5py.h5d.create(f.id, name.encode(), kind, h5py.h5s.create_simple((3,)), dcpl=untimed())
        d.write(h5py.h5s.ALL, h5py.h5s.ALL, values.astype(dtype), mtype=kind)


def fill_arrays(f: h5py.File) -> None:
    """The array class (made by the low-level API: h5py's own subarrays become dimensions of the dataset), of reals and of
    big-endian integers, nested, an attribute; opaque data, as h5py writes NumPy's void."""
    kind = h5py.h5t.array_create(h5py.h5t.IEEE_F64LE, (2, 3))
    data = np.arange(24, dtype="<f8").reshape(4, 2, 3)
    d = h5py.h5d.create(f.id, b"vectors", kind, h5py.h5s.create_simple((4,)), dcpl=untimed())
    d.write(h5py.h5s.ALL, h5py.h5s.ALL, data, mtype=kind)
    kind = h5py.h5t.array_create(h5py.h5t.STD_I16BE, (3,))
    data = (np.arange(6) - 3).astype(">i2").reshape(2, 3)
    d = h5py.h5d.create(f.id, b"triples_be", kind, h5py.h5s.create_simple((2,)), dcpl=untimed())
    d.write(h5py.h5s.ALL, h5py.h5s.ALL, data, mtype=kind)
    kind = h5py.h5t.array_create(h5py.h5t.array_create(h5py.h5t.STD_I32LE, (2,)), (2,))
    data = np.arange(12, dtype="<i4").reshape(3, 2, 2)
    d = h5py.h5d.create(f.id, b"nested", kind, h5py.h5s.create_simple((3,)), dcpl=untimed())
    d.write(h5py.h5s.ALL, h5py.h5s.ALL, data, mtype=kind)
    kind = h5py.h5t.array_create(h5py.h5t.IEEE_F32LE, (4,))
    a = h5py.h5a.create(f.id, b"weights", kind, h5py.h5s.create(h5py.h5s.SCALAR))
    a.write(np.array([0.5, 0.25, 0.125, 0.125], dtype="<f4"), mtype=kind)
    f.create_dataset("opaque", data=np.array([b"\x01\x02\x03\x04", b"\xff\x00\x10\x20"], dtype="V4"))


PARTICLES = np.dtype(
    [
        ("id", "<i4"),
        ("x", "<f8"),
        ("name", "S8"),
        ("pos", [("x", "<f4"), ("y", "<f4")]),
        ("v", "<f8", (3,)),
        ("flag", "?"),
        ("z", "<c16"),
        ("label", h5py.string_dtype()),
    ]
)


def particles() -> np.ndarray:
    """Four rows of a table of every kind of member: numbers, text, a compound, an array, a boolean, a complex number,
    text of variable length."""
    rows = np.zeros(4, dtype=PARTICLES)
    rows["id"] = [10, 20, 30, 40]
    rows["x"] = [0.5, 1.5, 2.5, 3.5]
    rows["name"] = [b"alpha", b"beta", b"gamma", b"delta"]
    rows["pos"]["x"] = [1, 2, 3, 4]
    rows["pos"]["y"] = [-1, -2, -3, -4]
    rows["v"] = np.arange(12).reshape(4, 3)
    rows["flag"] = [True, False, True, False]
    rows["z"] = [1 + 1j, 2 - 2j, 0, -1j]
    rows["label"] = ["one", "", "three", "four"]
    return rows


def fill_compounds(f: h5py.File) -> None:
    """Compound datasets as h5py writes NumPy's structured arrays: every kind of member, nested; chunked and compressed;
    big-endian members; an attribute."""
    f.create_dataset("particles", data=particles())
    f.create_dataset("particles_packed", data=np.concatenate([particles()] * 50), chunks=(16,), compression="gzip")
    mixed = np.zeros(3, dtype=[("a", ">i8"), ("b", ">f4"), ("c", "<u2")])
    mixed["a"] = [-1, 2**40, 3]
    mixed["b"] = [0.25, -0.5, 1.0]
    mixed["c"] = [65535, 0, 7]
    f.create_dataset("mixed_be", data=mixed)
    meta = np.zeros((), dtype=[("version", "<i4"), ("scale", "<f8")])
    meta["version"] = 3
    meta["scale"] = 0.125
    f.attrs["meta"] = meta


def fill_sequences(f: h5py.File) -> None:
    """Sequences of variable length of numbers, as h5py writes them (vlen_dtype): empty ones, of rank 2, unsigned, chunked
    and compressed, an attribute."""
    ints = h5py.vlen_dtype(np.dtype("<i4"))
    d = f.create_dataset("ints", (4,), dtype=ints)
    for i, row in enumerate([[1, 2, 3], [], [4], [5, 6]]):
        d[i] = np.array(row, dtype="<i4")
    reals = h5py.vlen_dtype(np.dtype("<f8"))
    d = f.create_dataset("grid", (2, 3), dtype=reals)
    for i in range(2):
        for j in range(3):
            d[i, j] = np.arange(i + j + 1, dtype="<f8") / 2
    bytes_ = h5py.vlen_dtype(np.dtype("u1"))
    d = f.create_dataset("bytes", (2,), dtype=bytes_)
    d[0] = np.array([255, 0, 7], dtype="u1")
    d[1] = np.array([128], dtype="u1")
    d = f.create_dataset("packed", (300,), dtype=ints, chunks=(64,), compression="gzip")
    for i in range(300):
        d[i] = np.arange(i % 5, dtype="<i4") + i
    f.attrs.create("lengths", [np.array([1, 2], dtype="<i2"), np.array([3], dtype="<i2")], dtype=h5py.vlen_dtype(np.dtype("<i2")))


def fill_references(f: h5py.File) -> None:
    """References as h5py writes them, the encoding before HDF5 1.12: to objects (a group, datasets, a null one) and to
    regions (a box, points, all, none); an attribute of references."""
    f.create_group("group")
    grid = f.create_dataset("group/grid", data=np.arange(30, dtype="<i4").reshape(5, 6))
    f.create_dataset("line", data=np.arange(10, dtype="<f8"))
    f.create_dataset("objects", data=[f["group"].ref, grid.ref, f["line"].ref, h5py.Reference()], dtype=h5py.ref_dtype)
    regions = [grid.regionref[1:3, 2:5], grid.regionref[0:5:2, 1], f["line"].regionref[...], f["line"].regionref[()]]
    f.create_dataset("regions", data=regions, dtype=h5py.regionref_dtype)
    points = grid.regionref[[0, 2, 4], :]  # rows: a hyperslab of three blocks
    f.create_dataset("rows", data=[points], dtype=h5py.regionref_dtype)
    f.attrs.create("objects", [f["line"].ref, f["group"].ref], dtype=h5py.ref_dtype)


def fill_times(f: h5py.File) -> None:
    """The time class, seconds of 4 and 8 bytes (H5T_UNIX_D32LE, D64LE): h5py writes it, the library's tools do not read it."""
    for name, kind, dtype in (("time32", h5py.h5t.UNIX_D32LE, "<i4"), ("time64", h5py.h5t.UNIX_D64LE, "<i8")):
        d = h5py.h5d.create(f.id, name.encode(), kind, h5py.h5s.create_simple((2,)), dcpl=untimed())
        d.write(h5py.h5s.ALL, h5py.h5s.ALL, np.array([-1, 1700000000], dtype=dtype), mtype=kind)


def pytables_file() -> None:
    """Write src/tests/files/pytables.h5 with PyTables (run by build/judges/tables/bin/python): a table of PyTables, with
    a nested column and an array column, chunked and compressed as PyTables makes it."""
    import tables

    class Pos(tables.IsDescription):
        x = tables.Float32Col(pos=0)
        y = tables.Float32Col(pos=1)

    class Particle(tables.IsDescription):
        id = tables.Int32Col(pos=0)
        energy = tables.Float64Col(pos=1)
        name = tables.StringCol(8, pos=2)
        pos = Pos()
        v = tables.Float64Col(shape=(3,), pos=4)

    with tables.open_file(FILES / "pytables.h5", "w", filters=tables.Filters(complevel=5, complib="zlib")) as h5:
        table = h5.create_table("/", "particles", Particle, "particles of PyTables")
        row = table.row
        for i in range(100):
            row["id"] = i
            row["energy"] = i / 4
            row["name"] = f"p{i}".encode()
            row["pos/x"] = i
            row["pos/y"] = -i
            row["v"] = [i, 2 * i, 3 * i]
            row.append()
        table.flush()


def types_file() -> None:
    """Write the reference files of the kinds and types of phase 3 (szaghi/HDFor#4), alone: the other files stay."""
    with h5py.File(FILES / "unsigned.h5", "w", libver=BOUNDS["superblock3"]) as f:
        fill_unsigned(f)
    with h5py.File(FILES / "enums.h5", "w", libver=BOUNDS["superblock3"]) as f:
        fill_enums(f)
    with h5py.File(FILES / "enums_superblock0.h5", "w", libver=BOUNDS["superblock0"]) as f:
        fill_enums(f)
    with h5py.File(FILES / "reals.h5", "w", libver=BOUNDS["superblock3"]) as f:
        fill_reals(f)
    with h5py.File(FILES / "complex.h5", "w", libver=BOUNDS["superblock3"]) as f:
        fill_complex(f)
    with h5py.File(FILES / "complex_class.h5", "w", libver=("v200", "v200")) as f:
        fill_complex_class(f)
    with h5py.File(FILES / "arrays.h5", "w", libver=BOUNDS["superblock3"]) as f:
        fill_arrays(f)
    with h5py.File(FILES / "compounds.h5", "w", libver=BOUNDS["superblock3"]) as f:
        fill_compounds(f)
    with h5py.File(FILES / "sequences.h5", "w", libver=BOUNDS["superblock3"]) as f:
        fill_sequences(f)
    with h5py.File(FILES / "references.h5", "w", libver=BOUNDS["superblock3"]) as f:
        fill_references(f)
    with h5py.File(FILES / "references_superblock0.h5", "w", libver=BOUNDS["superblock0"]) as f:
        fill_references(f)
    with h5py.File(FILES / "times.h5", "w", libver=BOUNDS["superblock3"]) as f:
        fill_times(f)
    with h5py.File(FILES / "compounds_superblock0.h5", "w", libver=BOUNDS["superblock0"]) as f:
        fill_compounds(f)


def ordered_file() -> None:
    """Write the reference file of the groups that keep the order of creation, alone: the other files stay as they are."""
    with h5py.File(FILES / "ordered.h5", "w", libver=BOUNDS["superblock3"], track_order=True) as f:
        fill_ordered(f)


def filters_file() -> None:
    """filters.h5: datasets through the filters HDFor reads besides deflate (szip, n-bit, scale-offset, LZF, zstd), each with
    a twin under /expected holding the values h5py reads of it, uncompressed. By build/corpus_venvs/filters/bin/python
    (h5py 3.16 with hdf5plugin, made by scripts/make_corpus.py)."""
    import hdf5plugin

    rng = np.random.default_rng(20261222)
    path = FILES / "filters.h5"
    smooth = (np.sin(np.arange(6000) / 50.0) * 1000).astype("<i4").reshape(60, 100)
    noise = rng.integers(-2**31, 2**31 - 1, size=(60, 100), dtype="<i4")
    reals = (np.round(np.cos(np.arange(6000) / 30.0) * 100) / 8 + 100).reshape(60, 100)  # eighths: they compress
    with h5py.File(path, "w", libver=BOUNDS["superblock3"]) as f:
        g = f.create_group("filtered")
        f.create_group("expected")

        def put(name, data, **options):
            g.create_dataset(name, data=data, **options)

        for kind in ("<u1", "<i2", ">i2", "<u2", "<i4", ">i4", "<i8", "<u8"):  # szip: each width, both orders
            wide = np.dtype(kind).itemsize * 8
            data = (smooth.astype("<i8") % (1 << min(wide - 1, 20))).astype(kind)
            name = f"szip_{kind[0] == '>' and 'be' or 'le'}_{kind[1:]}"
            put(name, data, chunks=(10, 50), compression="szip", compression_opts=("nn", 16))
            put(name + "_ec", data, chunks=(10, 50), compression="szip", compression_opts=("ec", 8))
        put("szip_scanline", smooth, chunks=(7, 30), compression="szip", compression_opts=("nn", 32))  # padded scanlines
        put("szip_zeros", np.zeros((60, 100), "<i4"), chunks=(30, 100), compression="szip", compression_opts=("nn", 8))
        put("szip_noise", noise, chunks=(20, 100), compression="szip", compression_opts=("nn", 32))
        put("szip_reals", reals, chunks=(10, 100), compression="szip", compression_opts=("nn", 16))
        put("szip_reals4", reals.astype("<f4"), chunks=(10, 100), compression="szip", compression_opts=("ec", 32))
        for level in (1, 3, 9, 19):  # zstd
            put(f"zstd_{level}", reals, chunks=(30, 100), **hdf5plugin.Zstd(clevel=level))
        put("zstd_noise", noise, chunks=(60, 100), **hdf5plugin.Zstd(clevel=3))
        put("zstd_zeros", np.zeros((60, 100), "<i8"), chunks=(60, 100), **hdf5plugin.Zstd(clevel=3))
        big = np.tile(reals, (3, 1))[:170]  # 170 x 100 reals in one chunk: 136 kB, more than a block of 128 kB
        put("zstd_large", big, chunks=big.shape, **hdf5plugin.Zstd(clevel=5))
        put("zstd_noise_bytes", rng.integers(0, 255, size=(20, 1000), dtype="u1"), chunks=(20, 1000), **hdf5plugin.Zstd())
        put("lzf", reals, chunks=(30, 100), compression="lzf")  # LZF
        put("lzf_noise", noise, chunks=(30, 100), compression="lzf")  # does not shrink: stored without the filter
        put("lzf_text", np.array([b"abcabcabc%d" % (i % 7) for i in range(500)]), chunks=(100,), compression="lzf")
        for kind in ("<i1", "<u1", "<i2", ">i2", "<u2", "<i4", "<u4", "<i8", "<u8"):  # scale-offset, integers
            data = (smooth.astype("<i8") // 7).astype(kind) if kind[1] != "u" else (np.abs(smooth) // 7).astype(kind)
            put(f"scaleoffset_{kind[0] == '>' and 'be' or 'le'}_{kind[1:]}", data, chunks=(10, 50), scaleoffset=0)
        put("scaleoffset_fixed_bits", np.abs(smooth).astype("<i4"), chunks=(10, 50), scaleoffset=12)
        put("scaleoffset_fill", smooth, chunks=(10, 50), scaleoffset=0, fillvalue=-7)
        put("scaleoffset_constant", np.full((60, 100), 5, "<i4"), chunks=(10, 50), scaleoffset=0)
        d = g.create_dataset("scaleoffset_holes", shape=(60, 100), dtype="<i4", chunks=(10, 50), scaleoffset=0,
                             fillvalue=-9)
        d[10:30, 0:50] = smooth[10:30, 0:50]
        for digits in (0, 1, 3):  # scale-offset, reals
            put(f"scaleoffset_real8_{digits}", reals, chunks=(10, 50), scaleoffset=digits)
            put(f"scaleoffset_real4_{digits}", reals.astype("<f4"), chunks=(10, 50), scaleoffset=digits)
        for kind, precision, offset in (("<i2", 12, 0), ("<i2", 9, 3), (">i4", 20, 4), ("<u1", 5, 2), ("<i8", 40, 10)):
            tid = h5py.h5t.py_create(np.dtype(kind)).copy()  # n-bit: an integer type of fewer bits than its width
            tid.set_precision(precision)
            tid.set_offset(offset)
            low = -(1 << (precision - 1)) if kind[1] == "i" else 0
            data = (low + (np.arange(6000, dtype="<i8") * 37) % (1 << precision)).astype(kind).reshape(60, 100)
            dcpl = h5py.h5p.create(h5py.h5p.DATASET_CREATE)
            dcpl.set_chunk((10, 50))
            dcpl.set_filter(h5py.h5z.FILTER_NBIT, h5py.h5z.FLAG_OPTIONAL)
            name = f"nbit_{kind[0] == '>' and 'be' or 'le'}_{kind[1:]}_{precision}_{offset}"
            dsid = h5py.h5d.create(g.id, name.encode(), tid, h5py.h5s.create_simple((60, 100)), dcpl=dcpl)
            dsid.write(h5py.h5s.ALL, h5py.h5s.ALL, data)
        put("deflate_then_szip_shuffle", smooth, chunks=(10, 50), shuffle=True, compression="szip",
            compression_opts=("nn", 16), fletcher32=True)  # with the filters HDFor had
        put("scaleoffset_deflate", smooth, chunks=(10, 50), scaleoffset=0, compression="gzip")
    # the twins from the file opened again: read just after the writes, the chunks would come from the library's cache, as
    # they were before a lossy filter (scale-offset of reals)
    with h5py.File(path, "r+") as f:
        for name in f["filtered"]:
            f["expected"].create_dataset(name, data=f["filtered"][name][()], compression="gzip", shuffle=True)
    print(f"{path.name}: h5py {h5py.version.version}, HDF5 {h5py.version.hdf5_version}, {path.stat().st_size} bytes")


def scales_file() -> None:
    """scales.h5: dimension scales attached by h5py (the library's H5DS): /field (y, x in C order) with the scales /x and /y;
    /partly (z, none, x), a scale in a group; /two_on_one, two scales on its one dimension; /plain, none."""
    path = FILES / "scales.h5"
    with h5py.File(path, "w", libver=BOUNDS["superblock3"]) as f:
        x = f.create_dataset("x", data=np.arange(4, dtype="<f8"))
        y = f.create_dataset("y", data=np.arange(3, dtype="<f8") * 10)
        z = f.create_dataset("group/z", data=np.arange(2, dtype="<i4"))
        w = f.create_dataset("w", data=np.arange(4, dtype="<f4"))
        for scale, name in ((x, "x"), (y, "y"), (z, "z"), (w, "w")):
            scale.make_scale(name)
        d = f.create_dataset("field", data=np.arange(12, dtype="<f8").reshape(3, 4))
        d.dims[0].attach_scale(y)
        d.dims[1].attach_scale(x)
        p = f.create_dataset("partly", data=np.arange(24, dtype="<i4").reshape(2, 3, 4))
        p.dims[0].attach_scale(z)
        p.dims[2].attach_scale(x)
        t = f.create_dataset("two_on_one", data=np.arange(4, dtype="<i2"))
        t.dims[0].attach_scale(x)
        t.dims[0].attach_scale(w)
        f.create_dataset("plain", data=np.arange(5, dtype="<i8"))
    print(f"{path.name}: {path.stat().st_size} bytes")


def virtual_file() -> None:
    """virtual.h5: data kept elsewhere; external links /linked (to /a of virtual_sources.h5), /linked_group (to its root),
    /nowhere (to a file that is not there). /external in two raw files of its directory (virtual_external_0.bin, _1.bin, named
    relative to it); /same, a virtual dataset of 4 rows mapped from /sources/a..d of this file; /other, from
    virtual_sources.h5; /partly, two rows mapped, the rest its fill value; /strided, every other element of a source."""
    import os

    here = os.getcwd()
    os.chdir(FILES)  # the external files are written where the names say, from the current directory
    try:
        values = np.arange(40, dtype="<f8").reshape(4, 10) * 0.5
        with h5py.File("virtual_sources.h5", "w", libver=BOUNDS["superblock3"]) as g:
            for i, name in enumerate("abcd"):
                g.create_dataset(name, data=values[i] + 100)
            g["a"].attrs["units"] = np.bytes_("m")
        with h5py.File("virtual.h5", "w", libver=BOUNDS["superblock3"]) as f:
            f.create_dataset("external", data=np.arange(30, dtype="<i4").reshape(3, 10) - 7,
                             external=[("virtual_external_0.bin", 16, 40), ("virtual_external_1.bin", 0, 80)])
            for i, name in enumerate("abcd"):
                f.create_dataset(f"sources/{name}", data=values[i])
            same = h5py.VirtualLayout(shape=(4, 10), dtype="<f8")
            other = h5py.VirtualLayout(shape=(4, 10), dtype="<f8")
            for i, name in enumerate("abcd"):
                same[i] = h5py.VirtualSource(".", f"/sources/{name}", shape=(10,))
                other[i] = h5py.VirtualSource("virtual_sources.h5", f"/{name}", shape=(10,))
            f.create_virtual_dataset("same", same, fillvalue=-1)
            f.create_virtual_dataset("other", other, fillvalue=-1)
            partly = h5py.VirtualLayout(shape=(4, 10), dtype="<f8")
            partly[1] = h5py.VirtualSource(".", "/sources/b", shape=(10,))
            partly[3, 2:7] = h5py.VirtualSource(".", "/sources/d", shape=(10,))[0:5]
            f.create_virtual_dataset("partly", partly, fillvalue=-9.5)
            strided = h5py.VirtualLayout(shape=(5,), dtype="<f8")
            strided[:] = h5py.VirtualSource(".", "/sources/c", shape=(10,))[::2]
            f.create_virtual_dataset("strided", strided, fillvalue=0)
            f.create_dataset("expected/same", data=f["same"][()])
            f.create_dataset("expected/other", data=f["other"][()])
            f.create_dataset("expected/partly", data=f["partly"][()])
            f.create_dataset("expected/strided", data=f["strided"][()])
            f.create_dataset("expected/external", data=f["external"][()])
            f["linked"] = h5py.ExternalLink("virtual_sources.h5", "/a")  # external links: to a dataset, to a group
            f["linked_group"] = h5py.ExternalLink("virtual_sources.h5", "/")
            f["nowhere"] = h5py.ExternalLink("no_such_file.h5", "/a")
    finally:
        os.chdir(here)
    print("virtual.h5, virtual_sources.h5, virtual_external_0.bin, virtual_external_1.bin")


def layout5_file() -> None:
    """chunks_layout5.h5: the datasets in chunks of the other files, by HDF5 2.0 at its own bound, whose filtered ones have
    a layout message of version 5 (the size of a filtered chunk in 8 bytes in the index)."""
    path = FILES / "chunks_layout5.h5"
    with h5py.File(path, "w", libver=("v200", "v200")) as f:
        fill_chunks(f)
    print(f"{path.name}: HDF5 {h5py.version.hdf5_version}, {path.stat().st_size} bytes")


def compound_arrays_file() -> None:
    """Write compound_arrays.h5: datasets of 3 elements, each an array of 2 compounds {i: int32, f: 4 float32}, as h5dump's
    tarray5.h5 holds them: /contiguous, /chunked (chunks of 2, deflate), and /nested, an array of 2 arrays of 3 such
    compounds. Element e, entry a of the array (the inner one fastest), number k of f: i = 10 * e + a, f = e + a / 10 +
    k / 100."""
    record = np.dtype([("i", "<i4"), ("f", "<f4", (4,))])

    def values(entries: int) -> np.ndarray:
        out = np.zeros((3, entries), dtype=record)
        for e in range(3):
            for a in range(entries):
                out[e, a]["i"] = 10 * e + a
                out[e, a]["f"] = [e + a / 10 + k / 100 for k in range(4)]
        return out

    def put(f: h5py.File, name: str, kind: h5py.h5t.TypeID, data: np.ndarray, chunked: bool = False) -> None:
        plist = h5py.h5p.create(h5py.h5p.DATASET_CREATE)
        if chunked:
            plist.set_chunk((2,))
            plist.set_deflate(6)
        d = h5py.h5d.create(f.id, name.encode(), kind, h5py.h5s.create_simple((3,)), dcpl=plist)
        d.write(h5py.h5s.ALL, h5py.h5s.ALL, np.ascontiguousarray(data), mtype=kind)

    compound = h5py.h5t.py_create(record)
    with h5py.File(FILES / "compound_arrays.h5", "w", libver=BOUNDS["superblock3"]) as f:
        put(f, "contiguous", h5py.h5t.array_create(compound, (2,)), values(2))
        put(f, "chunked", h5py.h5t.array_create(compound, (2,)), values(2), chunked=True)
        put(f, "nested", h5py.h5t.array_create(h5py.h5t.array_create(compound, (3,)), (2,)), values(6))
    print(f"compound_arrays.h5: {(FILES / 'compound_arrays.h5').stat().st_size} bytes")


def unknown_message_file() -> None:
    """Write bad/unknown_message.h5: three datasets of six integers (0 to 5) in headers of version 1, whose padding (a NIL
    message) is turned into a message of type 9, which the format reserves for tests and no reader understands. Its flags:
    none on /ignored (a reader skips it), bit 3 on /for_change (a reader that changes the file must not open the object),
    bit 7 on /always (no reader may open the object). The HDF5 library refuses /always."""
    path = FILES / "bad" / "unknown_message.h5"
    names = {"ignored": 0x00, "for_change": 0x08, "always": 0x80}
    with h5py.File(path, "w", libver=("earliest", "v108")) as f:
        for name in names:
            f[name] = np.arange(6, dtype="<i4")
    with h5py.File(path, "r") as f:
        headers = {name: h5py.h5g.get_objinfo(f.id, name.encode()).objno[0] for name in names}
    data = bytearray(path.read_bytes())
    for name, flags in names.items():
        at = headers[name]
        count, size = struct.unpack_from("<HxxI", data, at + 2)[0], struct.unpack_from("<I", data, at + 8)[0]
        where, end = at + 16, at + 16 + size
        while where + 8 <= end:
            kind, n = struct.unpack_from("<HH", data, where)
            if kind == 0:  # the padding: now an unknown message of the same size
                struct.pack_into("<HHB", data, where, 9, n, flags)
                break
            where += 8 + n
        else:
            raise SystemExit(f"{path.name}: no NIL message in the header of /{name} ({count} messages)")
    path.write_bytes(bytes(data))
    print(f"{path.name}: {len(data)} bytes")


def damaged_messages_file() -> None:
    """Write bad/damaged_messages.h5: four datasets of ten integers (0 to 9) in headers of version 1, each with one message
    damaged as the HDF5 library's own test files have them (CVE-2018-11206, h5stat_err_old_*):
    /fill_cut, its fill value longer than its message; /fill_old_cut, the same in the old fill value message, the new one
    turned into padding; /layout_v2, its layout written again in version 2 (dimensionality 2: the rank and the element), a
    sound control; /layout_v2_rank0, the same with dimensionality 0. The HDF5 library refuses all but /layout_v2."""
    path = FILES / "bad" / "damaged_messages.h5"
    names = ("fill_cut", "fill_old_cut", "layout_v2", "layout_v2_rank0")
    with h5py.File(path, "w", libver=("earliest", "v108")) as f:
        for name in names:
            f.create_dataset(name, data=np.arange(10, dtype="<i4"), fillvalue=-1)
    with h5py.File(path, "r") as f:
        headers = {name: h5py.h5g.get_objinfo(f.id, name.encode()).objno[0] for name in names}
    data = bytearray(path.read_bytes())
    for name in names:
        at = headers[name]
        size = struct.unpack_from("<I", data, at + 8)[0]
        where, end, found = at + 16, at + 16 + size, {}
        while where + 8 <= end:
            kind, n = struct.unpack_from("<HH", data, where)
            found.setdefault(kind, (where + 8, n))
            where += 8 + n
        (fill, _), (old, _), (layout, n) = found[5], found[4], found[8]
        if name == "fill_cut":  # version 2: version, time of space, time of fill, defined, size, value
            struct.pack_into("<I", data, fill + 4, 0x00F42400)
        elif name == "fill_old_cut":
            struct.pack_into("<H", data, fill - 8, 0)  # the new message is padding now
            struct.pack_into("<I", data, old, 0x00F42400)
        else:
            address = struct.unpack_from("<Q", data, layout + 2)[0]  # version 3 contiguous: version, class, address, size
            rank = 2 if name == "layout_v2" else 0
            body = struct.pack("<BBB5xQII", 2, rank, 1, address, 10, 4)
            data[layout : layout + n] = body + bytes(n - len(body))
    path.write_bytes(bytes(data))
    print(f"{path.name}: {len(data)} bytes")


def main() -> None:
    """Write every reference file."""
    documentation_file()
    python_file()
    FILES.mkdir(parents=True, exist_ok=True)
    old_shared_file()
    with h5py.File(FILES / "chunks_limits.h5", "w", libver=BOUNDS["superblock3"]) as f:
        fill_limits(f)
    grow_file()
    ordered_file()
    vlen_file()
    types_file()
    for name, libver in BOUNDS.items():
        path = FILES / f"{name}.h5"
        with h5py.File(path, "w", libver=libver) as f:
            fill(f)
        with h5py.File(path.with_name(f"chunks_{name}.h5"), "w", libver=libver) as f:
            fill_chunks(f)
        for written in (path, path.with_name(f"chunks_{name}.h5")):
            with open(written, "rb") as raw:
                print(f"{written.name}: superblock {raw.read(9)[8]}, {written.stat().st_size} bytes")


if __name__ == "__main__":
    import sys

    if sys.argv[1:] == ["grow"]:
        grow_file()
    elif sys.argv[1:] == ["ordered"]:
        ordered_file()
    elif sys.argv[1:] == ["vlen"]:
        vlen_file()
    elif sys.argv[1:] == ["types"]:
        types_file()
    elif sys.argv[1:] == ["pytables"]:
        pytables_file()
    elif sys.argv[1:] == ["layout5"]:
        layout5_file()
    elif sys.argv[1:] == ["filters"]:
        filters_file()
    elif sys.argv[1:] == ["scales"]:
        scales_file()
    elif sys.argv[1:] == ["virtual"]:
        virtual_file()
    elif sys.argv[1:] == ["cells"]:
        cells_file()
    elif sys.argv[1:] == ["compound_arrays"]:
        compound_arrays_file()
    elif sys.argv[1:] == ["unknown_message"]:
        unknown_message_file()
    elif sys.argv[1:] == ["damaged_messages"]:
        damaged_messages_file()
    else:
        main()
