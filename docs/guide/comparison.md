---
title: Comparison
---

# Comparison

HDFor beside the [HDF5 library](https://github.com/HDFGroup/hdf5) of The HDF Group and its Fortran interface, as of the
branch `main` (December 2026).

## In short

**Choose HDFor** when your program writes and reads arrays, in one process or from the ranks of an MPI program, and
building the HDF5 library for each compiler and each MPI is the hardest part of installing it. It is compiled with your
program, from Fortran sources only; its files are read by every HDF5 tool, and it reads what h5py, netCDF-4, PyTables,
VTK and JLD2 write.

**Choose the HDF5 library** when you need what HDFor leaves out on purpose: hard links, named and user-defined datatypes
written, fill values written, any filter plugin, growth along any dimension, a dataset shared by MPI ranks and compressed
while it grows, the virtual file layer and its drivers, or support by a company. The [map of the official
API](../reference/api-map) gives, for each of its 642 routines, the call of HDFor that does its work or the reason there is
none.

## What each does

| | HDFor | HDF5 library |
|---|---|---|
| **Format** | | |
| Files read | both layouts the library has written over the years, symbol tables and checksummed headers, either byte order ([the contract](./contract)) | every version |
| Files written | the format of HDF5 1.8 (superblock 2; 3 with `swmr=.true.`), read by every library from 1.8 on (virtual datasets and SWMR files from 1.10) ([For older readers](./writing#for-older-readers)) | every version, by choice of format |
| Metadata checksums | in every block written, but the index of a compressed dataset | in the newer format only, the default since 2.0 |
| **Data** | | |
| Kinds written | integers of 1, 2, 4, 8 bytes, signed and unsigned; reals of 4, 8 and 16 bytes; logicals; complex numbers; text of fixed and variable length; tables (compounds of numbers and text); sequences of variable length; references to objects and regions ([Writing a file](./writing)) | all, user-defined too |
| Kinds read | the same, and reals of 2 bytes, enumerations, bitfields, arrays, opaque, time; any compound by member ([Reading a file](./reading-kinds#kinds)) | all |
| Conversion between kinds | widening silently, narrowing with `convert=.true.`, a value that does not fit an error | yes, and user-defined conversions |
| Part of a dataset | boxes with steps, through a handle ([Parts of a dataset](./reading#parts-of-a-dataset)) | hyperslabs, unions of them, points |
| Datasets that grow | read, every index of their chunks; written along their last dimension ([Datasets that grow](./writing#datasets-that-grow)) | along any dimension |
| Filters written | shuffle, deflate, Fletcher-32, n-bit, scale-offset ([Compression](./compression)) | the same, szip, and any plugin |
| Filters read | the same, szip, LZF and zstd; Blosc, bitshuffle and other plugins refused by name | every filter it has a plugin for |
| Fill values | read | read and written |
| Dimension scales, netCDF-4 | written and read: a file of HDFor is a netCDF-4 file for netCDF-C ([The ecosystem](./ecosystem)) | yes (H5DS) |
| Data kept elsewhere | external links, raw data in another file, virtual datasets: written and read ([Data kept elsewhere](./elsewhere#writing-data-kept-elsewhere)) | the same, and more mappings of virtual datasets |
| **Files** | | |
| Change a file | add, grow, delete, move, rename attributes; `compact` writes it again without the space nothing uses ([Changing a file](./changing#changing-a-file)) | the same; the space freed is used again, `h5repack` |
| Walk a file | `visit` and `info`, as `H5Ovisit` and `H5Oget_info` list them ([Walking a file](./reading#walking-a-file)) | yes |
| Hard links, named datatypes, comments | read through; not written | yes |
| A reader while the writer runs | `swmr=.true.` and `refresh` ([While another program writes it](./live#while-another-program-writes-it)); h5py's SWMR readers read its files | SWMR |
| A run killed while it writes | whole up to the last `flush` or `close`, or refused ([A program that may not reach the end](./live#a-program-that-may-not-reach-the-end)) | can be left unreadable, unless flushed or in SWMR mode |
| Files in memory | built and read in a byte array ([Files in memory](./writing#files-in-memory)) | file images, and the core driver |
| File locking | none: one writer is the caller's rule | on by default since 1.10; `HDF5_USE_FILE_LOCKING=FALSE` turns it off |
| **Parallel** | | |
| One file from the ranks of an MPI program | each dataset owned by one rank, or shared by all and written in parts ([Parallel files](./parallel)) | yes, collective and independent |
| Non-blocking writes | `nonblocking=.true.`, completed by `wait` ([Parallel files](./parallel)) | the asynchronous VOL connector, event sets |
| Compressed datasets from several ranks | each by its owner; a shared one that grows is not compressed | yes, collectively |
| **Building** | | |
| Language | Fortran 2018 | C, with Fortran bindings |
| To install | nothing: compiled with your program; [PENF](https://github.com/szaghi/PENF) and [zip-fortran](https://github.com/jacobwilliams/zip-fortran), Fortran sources too | the library, built for each compiler and each MPI; zlib for deflate, libaec for szip |
| `.mod` files | your compiler's | `hdf5.mod` works only with the compiler that wrote it |
| Compilers tested on every push | gfortran, nvfortran, ifx, LFortran; FoBiS and fpm | the compilers of its CI, with CMake or Autotools |
| Licence | GPL v3, BSD-2, BSD-3 or MIT, your choice | BSD-style |
| Who maintains it | one author | The HDF Group, since 1998 |

<div class="hdfor-figure">

![The 642 routines of the official HDF5 API by module: 259 have a call of HDFor today, the others a reason in the map](/figures/coverage.svg){.light-only}
![The 642 routines of the official HDF5 API by module: 259 have a call of HDFor today, the others a reason in the map](/figures/coverage-dark.svg){.dark-only}

</div>

## The same work, the two APIs

The official API opens, uses and closes an identifier for each file, group, dataset, dataspace, datatype and property list;
HDFor names the object by its path and the options by keywords ([How HDFor's calls are shaped](../reference/api-map#how-hdfor-s-calls-are-shaped)).

| To | HDFor | HDF5 library (Fortran) |
|---|---|---|
| write an array | `f%write('/t', x, error)` | `h5screate_simple_f`, `h5dcreate_f`, `h5dwrite_f`, `h5dclose_f`, `h5sclose_f` (or `h5ltmake_dataset_f`) |
| write an attribute | `f%write('/t', 'K', error, attribute='units')` | `h5tcopy_f`, `h5tset_size_f`, `h5screate_f`, `h5acreate_f`, `h5awrite_f`, and their closes (or `h5ltset_attribute_string_f`) |
| read an array of unknown shape | `f%read_allocatable('/t', x, error)` | `h5dopen_f`, `h5dget_space_f`, `h5sget_simple_extent_dims_f`, allocate, `h5dread_f`, the closes |
| read a box | `d = f%dataset('/t')`, `f%read(d, x, error, start=, count=)` | `h5dget_space_f`, `h5sselect_hyperslab_f`, `h5screate_simple_f` for memory, `h5dread_f` with both spaces |
| compress | `f%write('/t', x, error, compression=6)` | `h5pcreate_f`, `h5pset_chunk_f`, `h5pset_shuffle_f`, `h5pset_deflate_f`, the property list to `h5dcreate_f` |
| grow a series | `f%declare(..., max_dims=)`, then `f%append(d, row, error)` | `h5pset_chunk_f` and unlimited dimensions, then `h5dset_extent_f`, a hyperslab and `h5dwrite_f` at each step |
| list a file | `f%visit('/', list, error)`, `f%info(path, about, error)` | `h5ovisit_f` with a callback, `h5oget_info_f` |
| one file from MPI ranks | `f%create(name, error, store=mpi_store(comm))` | `h5pset_fapl_mpio_f` on a file access list, `h5pset_dxpl_mpio_f` for collective writes |

The [cookbook](/cookbook/from-hdf5-mod) moves a program from `hdf5.mod` to HDFor; both can be used in the same program.

## Speed

Measured in one program that does the same with each, with the HDF5 library 2.3.0 ([Performance](./performance), its
dates and machines):

<div class="hdfor-figure">

![The time of HDFor against the HDF5 library 2.3.0 in the same program: 0.92 to 0.95 for large datasets, 0.36 and 0.39 for 100,000 small ones, 0.65 and 0.93 for one file from 7 MPI ranks](/figures/speed.svg){.light-only}
![The time of HDFor against the HDF5 library 2.3.0 in the same program: 0.92 to 0.95 for large datasets, 0.36 and 0.39 for 100,000 small ones, 0.65 and 0.93 for one file from 7 MPI ranks](/figures/speed-dark.svg){.dark-only}

</div>

- Writing and reading large datasets in one piece: HDFor 3 to 14 % faster with gfortran and nvfortran, on disk and in
  memory, from 70 MB to 2 GB.
- 100,000 small datasets: HDFor 1.4 to 2.8 times faster, because it writes the metadata of a file at once, when the file
  is closed or flushed.
- One file from 7 ranks: 6 to 8 % faster in memory and 28 to 51 % on disk in blocks; 7 to 63 % faster for a time series of
  a shared grid (on disk the library's times spread: by the fastest runs, about 30 %).
- Compression: HDFor's deflate, in Fortran, writes about half as fast as h5py with gfortran and ifx, more slowly with
  nvfortran; it reads at least as fast ([When not to compress](./compression#when-not-to)).

## Where each falls short

HDFor keeps a record of every dataset of a file in memory until the file is closed (about 700 bytes each: 215 MB for
102,400 datasets, [Performance](./performance#metadata-at-scale)); a series flushed at every step in SWMR mode takes room
(68 kB a step for one series), which `compact` gives back. It is tested on Linux on x86-64 only, by one author.

The HDF5 library is a large C library to build for every compiler and MPI, with Fortran modules tied to the compiler that
built them; its files can be left unreadable by a program killed while it writes, unless flushed or in SWMR mode; built to
be thread-safe, it serializes its calls with a global lock.

## fortio

[fortio](https://github.com/lazy-fortran/fortio) (MIT) reads and writes HDF5 from Fortran without the HDF5 library too.
Version 0.3.0, seen on 2026-12-15:

| | HDFor | fortio |
|---|---|---|
| C in it | none | its input, output and deflate |
| Reads | [what numerical codes write](./features), every index of the chunks | every index of the chunks, every class of datatype |
| Writes | the kinds of the table above, rank 0 to 7, compressed or not, from MPI ranks too | 8-byte reals, 4- and 8-byte integers, complex, strings |
| Compilers in its tests | gfortran, nvfortran, ifx, LFortran | gfortran |

To read a file that HDFor refuses by name, try it.

HDFor is not a product of The HDF Group.
