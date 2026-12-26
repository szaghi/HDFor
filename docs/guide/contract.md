---
title: The contract
---

# The contract

The part of the HDF5 file format that HDFor reads and writes. Sections are those of the
[HDF5 File Format Specification](https://support.hdfgroup.org/documentation/hdf5/latest/_f_m_t3.html), version 3.0. The names in the
first column are those of `scripts/walk.py`, which follows a file without any HDF5 library and lists what it is made of:

```bash
python3 scripts/walk.py --contract docs/guide/contract.md results.h5
```

It fails when a file holds a structure that has no row here; with `--written`, also when a file that HDFor wrote holds one
whose Written column says *no* (`scripts/judge_written.sh` runs it on every file the tests write, on every compiler of the CI). *Refused* means an error that names the feature: HDFor never
returns a wrong value for what it does not know, and never passes a dataset over in silence. *Ignored* means that the
structure carries nothing a reader needs.

## The file

| Structure | Section | Read | Written |
|---|---|---|---|
| `superblock 0`, `superblock 1` | II.A | yes | no |
| `superblock 2` | II.A | yes | yes |
| `superblock 3` | II.A | yes | yes, for a file written with `swmr=.true.` |
| `B-tree K`, `driver info 0`, `file space info 0`, `file space info 1`, `shared message table 0` | IV.A.2 | ignored | no |
| `metadata cache image` | IV.A.2 | refused by name | no |

A superblock may start at byte 0, 512, 1024 and so on, doubling. Version 3 is version 2 with flags for concurrent access:
HDFor writes it, flagged while the file is open, for a file that readers follow as it grows
([While another program writes it](./live#while-another-program-writes-it)); HDF5 reads it from 1.10 on.

## Object headers

| Structure | Section | Read | Written |
|---|---|---|---|
| `object header 1` | IV.A.1.a | yes | its first block, rewritten in place, for an object there before that keeps its address |
| `object header 2` | IV.A.1.b | yes | yes |
| `continuation` | IV.A.2.q | yes | yes, for an object that keeps its address: a dimension scale, the objects of a file written with `swmr=.true.` |
| `nil`, `reference count`, `comment`, `modification time old` | IV.A.2 | ignored | `nil`, in the first block of an object that keeps its address |
| `modification time` | IV.A.2 | read by `info` | no |
| `shared message 1`, `shared message 2`, `shared message 3`, `shared message in an attribute` | IV.A.2 | refused, but for a datatype stored in an object of its own | no |

A message of a type the specification does not define, or of type 9 (kept by the format for its tests), is skipped, unless
its flags forbid it: with bit 7 the object is refused, with bit 3 it is refused in a file opened with `action='readwrite'`,
as the HDF5 library refuses it (`HDF5_ERROR_UNSUPPORTED`, the type named).

## Groups and links

| Structure | Section | Read | Written |
|---|---|---|---|
| `symbol table`, `v1 B-tree groups`, `symbol table node 1` | III.A.1, III.B to III.D | yes | no |
| `local heap 0` | III.D | yes | for the names of the files of a dataset kept in other files (`external=`) |
| `link info 0`, `group info 0` | IV.A.2.c, IV.A.2.k | yes | yes |
| `link 1` | IV.A.2.g | yes | yes |
| `fractal heap 0`, `fractal heap direct block 0` | III.G | yes | yes |
| `fractal heap indirect block 0`, `fractal heap huge object`, `fractal heap tiny object` | III.G | yes | no |
| `filtered fractal heap` | III.G | refused | no |
| `global heap collection 1` | III.E | yes, for text and sequences of variable length | yes, for text and sequences of variable length |
| `v2 B-tree type 5` (names of links) | III.A.2 | yes | yes |
| `v2 B-tree type 8` (names of attributes), `v2 B-tree type 1` (huge objects) | III.A.2 | yes | no |
| `hard link` | III.C, IV.A.2.g | yes | yes |
| `soft link` | III.C, IV.A.2.g | yes | yes, `link(path, target, error)` |
| `external link` | IV.A.2.g | yes: followed, the object read whole from the other file (from the current directory, else from that of the file) | yes, `link(path, target, error, file)` |

A group of at most 8 links is written with the links in its header; a larger one with one heap block and a B-tree.

## Shapes and kinds

| Structure | Section | Read | Written |
|---|---|---|---|
| `dataspace 1 scalar`, `dataspace 1 simple` | IV.A.2.b | yes, up to rank 7 | no |
| `dataspace 2 scalar`, `dataspace 2 simple` | IV.A.2.b | yes, up to rank 7 | yes, with the dimensions it can grow to for a dataset that grows |
| `dataspace 2 null` | IV.A.2.b | as a dataset without elements | no |
| `datatype 1 integer`, `datatype 2 integer`, `datatype 3 integer` | IV.A.2.d | signed and unsigned, of 1, 2, 4 and 8 bytes, either byte order; fewer bits in use than the width (a precision and a bit offset, as n-bit needs): those bits, the sign extended | version 1, little-endian; unsigned with `unsigned=.true.` |
| `datatype 1 real`, `datatype 2 real`, `datatype 3 real` | IV.A.2.d | IEEE, of 2, 4, 8 and 16 bytes, either byte order | version 1, little-endian; of 16 bytes with `-DPENF_R16P` |
| `datatype 1 text`, `datatype 2 text`, `datatype 3 text` | IV.A.2.d | fixed length, any padding | version 1, padded with blanks, ASCII or UTF-8 |
| `datatype 1 compound`, `datatype 2 compound`, `datatype 3 compound`, `datatype 4 compound`, `datatype 5 compound` | IV.A.2.d | by member, `member=`, nested by path; a complex number as h5py writes it (two reals `r` and `i`) | version 3: tables (`hdf5_table`), complex numbers |
| `datatype 1 enumeration`, `datatype 2 enumeration`, `datatype 3 enumeration`, `datatype 4 enumeration`, `datatype 5 enumeration` | IV.A.2.d | as the integers of its base; names and values by `enumeration` | version 1, logicals as h5py's booleans |
| `datatype 1 variable-length`, `datatype 3 variable-length`, `datatype 4 variable-length` | IV.A.2.d | text, ASCII or UTF-8, from the global heap (III.E); sequences of numbers, by `read_sequences` | version 1: text, with `variable=.true.`; sequences of numbers |
| `datatype 1 reference`, `datatype 3 reference`, `datatype 4 reference` | IV.A.2.d | to objects and regions; from HDF5 1.12 on, to attributes too; as paths and boxes | version 1: to objects and to regions |
| `datatype 2 array`, `datatype 3 array`, `datatype 4 array` | IV.A.2.d | as numbers of its base, more dimensions, nested too | no |
| `datatype 1 bitfield` | IV.A.2.d | of 1, 2, 4 and 8 bytes, as unsigned integers, either byte order | no |
| `datatype 5 complex` | IV.A.2.d | of reals of 4, 8 and 16 bytes | no |
| `datatype 1 opaque` | IV.A.2.d | as bytes, a first dimension of their size; its tag not read | no |
| `datatype 1 time` | IV.A.2.d | seconds of 4 and 8 bytes, as signed integers of their width | no |

Unsigned integers have no Fortran kind of their own: they are read into a wider one (`uint64` into `I8P`, a value above
`huge(1_I8P)` an error). Reals of 2 bytes are read into `R4P` or `R8P`; those of 16 bytes into `real(R16P)` where the compiler
has it, else into `R8P` with `convert=.true.`. The six kinds are
read into one another as [Reading a file](./reading-kinds#kinds) tells: widening silently, any other pair with `convert=.true.`,
a value that does not fit an error.

## Attributes

| Structure | Section | Read | Written |
|---|---|---|---|
| `attribute 1`, `attribute 2` | IV.A.2.m | yes | no |
| `attribute 3` | IV.A.2.m | yes | yes |
| `attribute info 0` | IV.A.2.v | yes, and the attributes in a fractal heap | yes, in the header of every object of version 2 with attributes, compact (no heap) |

A written attribute lives in the header of its object: 64 kB at most, its name and shape included.

## Data

| Structure | Section | Read | Written |
|---|---|---|---|
| `layout 1 contiguous`, `layout 2 contiguous`, `layout 3 contiguous`, `layout 4 contiguous` | IV.A.2.i | yes | version 3 |
| `layout 1 compact`, `layout 2 compact`, `layout 3 compact`, `layout 4 compact` | IV.A.2.i | yes | no |
| `layout 1 chunked`, `layout 2 chunked`, `layout 3 chunked`, `v1 B-tree chunks` | IV.A.2.i, III.A.1 | yes | version 3 |
| `layout 4 chunked`, `chunks by single chunk`, `chunks by implicit` | IV.A.2.i, VII.A, VII.B | yes | no |
| `layout 5 chunked` (HDF5 2.0: as version 4, the size of a filtered chunk in 8 bytes in its index) | IV.A.2.i | yes, by every index | no |
| `chunks by fixed array`, `fixed array 0`, `fixed array pages` | VII.C | yes | no |
| `chunks by extensible array`, `chunks by v2 B-tree` | VII.D, VII.E | yes: the array's super blocks and paged data blocks, the B-tree at any depth; with and without filters | no |
| `layout 4 virtual` | IV.A.2.i | yes: the mappings done in memory (sources in the file or in others; selections all, boxes, regular hyperslabs, points; not without limit), the rest the fill value | yes, `virtual`: each source a box of a dataset of this file or of another, seen at a box |
| `external files 1` | IV.A.2.h | yes: the raw data read from the other files, in order | yes, `external=`: the array whole in one file, next to this one when its name is relative |
| `layout 5 virtual`, `layout 5 compact`, `layout 5 contiguous`, `layout 6` | IV.A.2.i | refused | no |
| `fill value 1`, `fill value 2`, `fill value 3`, `fill value old` | IV.A.2.e, IV.A.2.f | yes | version 3, none defined |

A dataset whose storage was never allocated reads as its fill value, or as zeros. A fill value longer than its message, or
a layout of version 1 or 2 of dimensionality 0 or above 33, is a damaged file: the dataset is refused, as the HDF5 library
refuses it, even where its data are all written.

## Filters

| Structure | Section | Read | Written |
|---|---|---|---|
| `filters 1` | IV.A.2.l | yes | no |
| `filters 2` | IV.A.2.l | yes | yes |
| `filter shuffle`, `filter deflate`, `filter fletcher32` | IV.A.2.l | yes | yes, on request |
| `filter nbit`, `filter scaleoffset` | IV.A.2.l | yes: n-bit of an atomic datatype; scale-offset of integers and of reals by decimal digits, as the library writes them | yes, on request: n-bit of integers, scale-offset of integers and reals (`nbit=`, `scale_offset=`) |
| `filter szip`, `filter 32000` (LZF), `filter 32015` (zstd) | IV.A.2.l | yes: szip as libaec decodes it | no |
| `filter 32001` (Blosc), `filter 32008` (bitshuffle), and any other | IV.A.2.l | refused, by name or number | no |

## Limits

- Addresses and lengths of 2, 4 or 8 bytes are read; 8 are written.
- Names are compared byte by byte. Those of a written object may have 1 to 1,024 characters, without `/`.
- An object reached through more than 32 soft links is refused, so that a loop ends.
