---
title: Design
---

# Design

HDFor is made of layers, and each one knows only the layer below it.

<div class="hdfor-figure">

![The layers of HDFor: a program calls hdf5_file by path; a reader and a writer turn the calls into the structures of the format; filters in Fortran compress; four stores hold the bytes: a file, memory, an image of a file being written, MPI-IO](/figures/architecture.svg){.light-only}
![The layers of HDFor](/figures/architecture-dark.svg){.dark-only}

</div>

- **`hdf5_file`** (`hdfor_file.F90`) is what a program uses: every call by path, or through the handle of a dataset, with an
  optional error.
- **The reader** (`hdfor_context.F90` and the modules of each structure: `hdfor_superblock`, `hdfor_header`, `hdfor_btree`,
  `hdfor_heap`, `hdfor_group`, `hdfor_types`, `hdfor_chunk`, `hdfor_walk`) follows a file from its superblock to the data.
- **The writer** (`hdfor_writer.F90`) keeps the objects of a file being written in memory, puts each dataset's data in the
  file as it comes, and lays out the metadata at `flush` and `close`: headers, heaps and B-trees after the data, the
  superblock last.
- **The filters** (`hdfor_filter`, `hdfor_filter_bits`, `hdfor_zlib`, `hdfor_szip`, `hdfor_lzf`, `hdfor_zstd`) compress
  and check chunks, in Fortran: deflate from zip-fortran, the rest in HDFor.
- **The stores** hold the bytes.

## What a file is made of

<div class="hdfor-figure">

![The bytes of plate.h5, the first file of the tutorial, by address: the superblock at byte 0, then the data of x, y and the temperature, then four object headers; the data are written first, the metadata at close, the superblock last](/figures/anatomy.svg){.light-only}
![The bytes of plate.h5, the first file of the tutorial, by address](/figures/anatomy-dark.svg){.dark-only}

</div>

The data go to the file as they come; the metadata that says where they are is written once, after them, when the file is
flushed or closed, and the superblock, the first bytes of the file, last. Until then the file holds no superblock and no
tool opens it: a file is whole up to its last `flush`, or is not a file ([A program that may not reach the
end](./writing#a-program-that-may-not-reach-the-end)). A change adds after the end and leaves what was there; the objects that
must keep their address, dimension scales and those of a file written with `swmr=.true.`, get their first block written
again in place, leading to the rest ([Changing a file](./writing#changing-a-file)).

## The byte store

`byte_store` is an abstract type: open, create, read and write numbers at a position, size, flush, close. `stream_store` is a
file opened by Fortran's stream access; `memory_store` a file in an array of bytes ([Files in memory](./writing#files-in-memory));
the image store a file being written as it would be if it were flushed now, which the reading calls of a file being written read
([Reading a file being written](./reading#reading-a-file-being-written)). Nothing above them names a Fortran unit, so that another
store takes their place without a change elsewhere: `mpi_store` (`src/mpi/`, compiled only by the MPI modes) writes a file from
all the ranks of an MPI program.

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
