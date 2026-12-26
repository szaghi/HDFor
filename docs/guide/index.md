---
title: About
---

# About

HDFor (**H**ierarchical **D**ata **F**ormat in F**or**tran) reads and writes [HDF5](https://www.hdfgroup.org/solutions/hdf5/)
files from modern Fortran, without the HDF5 library. HDF5 is a file format with a public
[specification](https://support.hdfgroup.org/documentation/hdf5/latest/_f_m_t3.html) and one C library that everybody
uses; HDFor implements the part of the format that numerical codes use, in standard Fortran, from the specification.

What a Fortran program gains:

- **nothing to install**: no HDF5, no zlib, no build of HDF5 for each compiler and each MPI;
- **no foreign `.mod` file**: `hdf5.mod` works only with the compiler that wrote it, HDFor is compiled with your program;
- **the same files**: h5dump, h5py and ParaView open what HDFor writes, and HDFor opens what the C library writes.

It does not imitate the API of the C library, and it does not implement all of HDF5: the [feature map](./features)
tells what it covers, and what lies outside is an error that names itself, never a wrong value.

## Status

Version 1.0 covers what the [feature map](./features) lists. These pages follow the branch `main`: what it adds to the
last release is in the [changelog](./changelog), and the pages of those features say so. The ranks of an MPI program write
[one file together](./parallel), each dataset owned by one rank or shared by all; what comes next is in the
[plan](https://github.com/szaghi/HDFor/issues/4).

## Where to go

| If you want to | Read |
|---|---|
| build it, or add it to your project | [Installation](./installation) |
| see it at work | [Quick start](./quickstart) |
| learn it step by step | [Tutorial](/tutorial/) |
| solve one problem | [Cookbook](/cookbook/) |
| write a file, or read one | [Writing a file](./writing), [Reading a file](./reading); kinds: [written](./writing-kinds), [read](./reading-kinds) |
| link to other objects and files, change a file, follow one being written | [Links and other files](./elsewhere), [Changing a file](./changing), [A file while it is written](./live) |
| know what it covers | [Feature map](./features) |
| find a call, or the counterpart of a routine of `hdf5.mod` | [Reference](/reference/), [the official API, mapped](/reference/api-map) |
| write one file from the ranks of an MPI program | [Parallel files](./parallel), [MPI-IO and file systems](./mpi-io) |
| choose between it and the HDF5 library | [Comparison](./comparison), [Performance](./performance) |
| know why it is as it is | [Design](./design), [Decisions](./decisions) |
| know how it is tested | [Testing](./testing) |
| help | [Contributing](./contributing) |

HDFor is not a product of The HDF Group, which makes HDF5 and its library.
