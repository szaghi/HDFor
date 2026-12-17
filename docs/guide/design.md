---
title: Design
---

# Design

HDFor is made of layers, and each one knows only the layer below it.

```mermaid
flowchart TD
  api["<b>hdf5_file</b><br>open, read, write, close: paths and arrays"]
  objects["<b>objects</b><br>groups, datasets, attributes, kinds and shapes"]
  structures["<b>structures</b><br>superblock, headers, B-trees, heaps, chunk indexes"]
  metadata["<b>bytes and checksums</b><br>numbers to and from bytes, lookup3, Fletcher-32, Adler-32"]
  store["<b>byte store</b><br>bytes at a position, and nothing else"]
  api --> objects --> structures --> metadata --> store
  store --> stream["<b>stream_store</b><br>Fortran stream access"]
  store --> mpi["<b>mpi_store</b><br>MPI-IO, every rank of a communicator"]
```

## The byte store

`byte_store` is an abstract type: open, create, read and write numbers at a position, size, flush, close. The one that exists,
`stream_store` is a file opened by Fortran's stream access. Nothing above it names a Fortran unit, so that another store takes its
place without a change elsewhere: `mpi_store` (`src/mpi/`, compiled only by the MPI modes) writes a file from all the ranks of an
MPI program.

The store also knows its ranks: which rank this is, how many there are, which rank's writes reach the file, and the two things
the ranks must do together, agree that none has failed and sum numbers. A store of one process answers them alone; `mpi_store`
asks MPI. The rest of the library runs the same on every rank: every rank declares every dataset ([Parallel files](./parallel)),
so every rank holds the same tree and places every dataset at the same address.

Numbers go to the store in their own kind, not as bytes: an array of reals is written from where it is, with no copy.

## Bytes

The metadata of HDF5 is made of little-endian unsigned integers of 1 to 8 bytes. Fortran has no unsigned integers: HDFor keeps them
in signed ones of 64 bits. Addresses of 8 bytes with all the bits set mean *nowhere*, and come out as -1.

A block of metadata is read whole, its checksum verified, and then decoded by a `byte_cursor`. A cursor never reads past its
block: it gives zeros and remembers, and the caller looks once, at the end. A damaged file can therefore give a wrong number
for a moment, never a read out of bounds.

## Metadata in memory

The structures read are kept, so that finding a thousand names in a group reads the top of its B-tree once: the nodes of B-trees and
the blocks of heaps up to 64 MB, the headers of the last objects apart, and under them pages of 64 kB of the file. Large data never
go through these: they are read from the file into the variable.

## Errors

Every public procedure takes an optional `error`, of type `hdf5_error`: a code, a message and, when the fault is in the file,
the byte where it was found. Without it a failure stops the program with the message. The first error is the one reported.
