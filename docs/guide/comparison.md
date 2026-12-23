---
title: Comparison
---

# Comparison

HDFor beside the [HDF5 library](https://github.com/HDFGroup/hdf5) with its Fortran interface.

| | HDFor | HDF5 library |
|---|---|---|
| Language | Fortran | C, with Fortran bindings |
| To install | nothing: compiled with your program | the library, built again for each compiler and each MPI; zlib for deflate |
| `.mod` files of another compiler | none | `hdf5.mod` works only with the compiler that wrote it |
| Calls to write an array | 3 | 9, each with its status |
| Kinds | integers of 1, 2, 4, 8 bytes, signed and unsigned, reals of 4, 8 and 16 (2 read), text of fixed and variable length, logicals, complex numbers, tables (compounds), sequences of variable length, references; enumerations and bitfields read; read into one another | all, and user-defined, compound, variable-length, references |
| Conversion between kinds | widening silently, narrowing with `convert=.true.`, a value that does not fit an error | yes |
| Part of a dataset | [boxes with steps](./reading#parts-of-a-dataset), through a handle | yes, hyperslabs and points |
| Change a file | [adding to it](./writing#changing-a-file): groups, datasets, attributes, deleted and replaced; the rest [planned](https://github.com/szaghi/HDFor/issues/4) | yes |
| Datasets that grow | read, every index of their chunks; [written](./writing#datasets-that-grow) along their last dimension | yes, along any |
| Filters | shuffle, deflate, Fletcher-32 written and read; szip, n-bit, scale-offset, LZF and zstd read | the same, all written, plugins |
| Dimension scales, netCDF-4 | [written and read](./ecosystem): a file of HDFor is a netCDF-4 file for netCDF-C | yes (H5DS) |
| Data kept elsewhere | external links followed and written; data in other files and virtual datasets [read](./reading#data-kept-elsewhere) | all written and read |
| Files in memory | [built and read in a byte array](./writing#files-in-memory) | yes (file images) |
| The files of the ecosystem | the [corpus](./testing#the-corpus) (h5py, netCDF-4, PyTables, VTK, JLD2, the plugins' filters) read as h5py reads it, but Blosc and bitshuffle | yes, with the plugins |
| Readers of its files | HDF5 1.8 and later ([checked](./writing#for-older-readers)) | every version, by choice of format |
| A run killed while it writes | whole up to the last `flush`, or refused | can be left unreadable, unless flushed or in SWMR mode |
| Metadata checksums | in every block written, but the index of a compressed dataset | in the newer format only, the default since 2.0 |
| Parallel files, MPI-IO | [one file by all the ranks](./parallel), each dataset written by one rank; datasets shared by the ranks [planned](https://github.com/szaghi/HDFor/issues/4) | yes |
| Uncompressed reading and writing | [as fast or faster](./performance) | |
| Compression | [writes about half as fast as h5py](./compression#when-not-to) with gfortran and ifx, slower with nvfortran; reads at least as fast | zlib |
| Who maintains it | one author | The HDF Group, since 1998 |

Choose the HDF5 library when you need any *no* of the first column. Choose HDFor when your program writes and reads arrays,
and the library is the hardest part of installing it.

Routine by routine, the [map of the official API](../reference/api-map) says what HDFor gives for each of the 567 routines
of the Fortran interface: a call today, the step of the plan that brings it, or why it has none.

## fortio

[fortio](https://github.com/lazy-fortran/fortio) (MIT) reads and writes HDF5 from Fortran without the HDF5 library too. Version 0.3.0, seen on 2026-12-15:

| | HDFor | fortio |
|---|---|---|
| C in it | none | its input, output and deflate |
| Reads | [what numerical codes write](./features) | more: every index of the chunks, every class of datatype |
| Writes | six kinds, rank 0 to 7, text | 8-byte reals, 4- and 8-byte integers, complex, strings |
| Compilers in its tests | gfortran, nvfortran, ifx, LFortran | gfortran |

To read a file that HDFor refuses by name, try it.

HDFor is not a product of The HDF Group.
