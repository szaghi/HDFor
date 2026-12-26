# Changelog

All notable changes to this project are documented here.
Versions follow [Semantic Versioning](https://semver.org/).
Format follows [Keep a Changelog](https://keepachangelog.com/).

## [1.1.0] — 2026-12-26
### Added
- Walk a file, and what is known of an object

- Write n-bit and scale-offset

- Write data kept elsewhere: raw in another file, virtual datasets

- Delete, move, compact

- Single writer, many readers

- Read the members of an array of compounds


### Documentation
- **api-map**: No row of the official API waits for a step

- Every page says what main does, and the contract is checked

- Figures drawn from the repository, in place of the gallery

- **comparison**: HDFor beside the HDF5 library, as main is

- Tutorials and recipes for what came since 0.9

- What 1.0.0 lacks, said where it matters; pages easier to follow

- **performance**: The serial benchmarks measured again, on main

- The damaged files and the HDF5 test files measured again

- **testing**: The 418 problems on the HDF5 test files, sorted out

- **performance**: The parallel benchmarks measured again, on main

- **guide**: The two long pages split into seven topic pages

- **guide**: Every sample of the guide compiled and run


### Fixed
- **writer**: An object with attributes lists them for the library

- **writer**: Dimension scales right when nvfortran builds HDFor

- **tools**: Compare arrays and opaque data as read gives them

- Refuse the objects the format says a reader must not open


### Performance
- Read an array element without a second copy of its data


## [1.0.0] — 2026-12-24
### Added
- Read szip, n-bit, scale-offset, LZF and zstd

- Dimension scales, and files that netCDF-4 reads

- Files in memory

- Read data kept elsewhere: external links, other files, virtual datasets

- Dimension scales list their datasets (REFERENCE_LIST)


### Changed
- **dataset**: Copy the names of other files by transfer again

- **api**: Copy from another file by source=, messages of 1,024 characters ⚠ BREAKING CHANGE


### Documentation
- **testing**: The corpus, and what HDFor reads of it today

- G4, what the ecosystem writes HDFor reads

- The reference tells the API as it is, before the freeze

- The decisions of the plan, in the docs

- **decisions**: D25, which objects keep their address when a file changes


### Fixed
- Read the layout version 5 that HDF5 2.0 writes, and its compounds

- **writer**: A file written by an object used before has nothing of the files before

- A scale, or a dataset with scales, that changes keeps its address

- **api**: What the API shows is what it means, before the freeze


## [0.9.0] — 2026-12-22
### Added
- **mpi**: Hints and alignment for the file system

- **mpi**: Gather a rank's writes that follow one another

- **mpi**: Read in parallel

- **mpi**: Compressed shared datasets

- **mpi**: Non-blocking writes

- **mpi**: Non-blocking writes read the array in place, copy optional

- **examples**: A GPU code's checkpoint written while the GPU computes


### Documentation
- **performance**: The file system's options on a cluster's NFS

- **mpi**: Keep OMPIO's locks across nodes on NFS

- **mpi**: Alignment does not make an unlocked NFS file safe across nodes

- **parallel**: Where one file from several nodes is safe

- **parallel**: Why OMPIO's default lock is slow on NFS

- **parallel**: MPI-IO and the file systems, with best practice

- Every mode, variable, script and store option documented

- **parallel**: What MOTIOn's G4 aligned case measured

- **parallel**: One file aligned from 4 nodes x 64 of NFS, measured

- **parallel**: One file against a file for each rank, 4 nodes of NFS

- **performance**: The metadata of 10^5 datasets on Lustre

- **installation**: The dependencies of HDFor

- **mpi-io**: Turn off Open MPI's write data sieving

- **performance**: Where the time of close goes, on Lustre

- **performance**: The headers in parts, measured

- **performance**: The records lighter, measured

- **examples**: Non-blocking writes in a program the MPI tests build

- **parallel**: The in-place contract, one process, a dataset written twice

- **parallel**: Data on the GPU, the checkpoint hidden behind the steps


### Fixed
- **mpi**: Set the size of a file before closing it, as the library does

- **mpi**: Aligned files of several nodes safe on NFS without the lock

- **mpi**: The bytes no rank writes in a shared dataset are zeros

- **writer**: No array temporary on the stack for large writes

- **file**: Reads of a file being written complete the writes started first

- **file**: No unused-argument warning for the copy of a value

- **mpi**: Rank 0 shares the metadata again when built with nvfortran -acc


### Performance
- **mpi**: The file system's options, measured against parallel HDF5

- **mpi**: Rank 0 alone lays out the metadata of a file of all the ranks

- **mpi**: The owners encode the headers of their datasets

- **mpi**: The owners' headers gathered by rank 0, written in one block

- **writer**: The chunks of a dataset held apart from its record


## [0.8.0] — 2026-12-18
### Added
- Unsigned integers read, into the next wider kind

- Enumerations, booleans and bitfields read; logicals written

- Complex numbers and every real kind

- Array, opaque and bitfield types

- Compound types, variable-length sequences and references


### Fixed
- **judges**: See the damage of every kind of dataset and of the superblock


### Performance
- **mpi**: A time series of a shared grid against parallel HDF5

- **mpi**: A shared dataset that grows takes chunks of 1 MiB

- **mpi**: One sync a flush, before the superblock


## [0.7.0] — 2026-12-18
### Added
- One group that keeps the order of its links

- Read a file while it is written

- Make a dataset that grows smaller

- The chunks of a dataset, asked and read back

- Text of variable length that grows

- Copy a group or a dataset from another file

- Unsigned integers there before grow

- **mpi**: Change a file by the ranks together


### Performance
- What the writer knows, answered without the image


## [0.6.0] — 2026-12-17
### Added
- Read numbers in another kind

- Write integers unsigned

- Read text of variable length

- Write text of variable length, and UTF-8

- **mpi**: Shared datasets


### Documentation
- Read the text Python writes, in the cookbook


## [0.5.0] — 2026-12-17
### Added
- Open a file to add to it

- Change the attributes of what a file has

- Grow the datasets a file has

- Soft links

- Groups that keep the order of creation

- Copy a dataset in a file


## [0.4.0] — 2026-12-17
### Added
- Read datasets that grow in the newer format

- Datasets that grow


### Fixed
- A full disk no longer aborts a program built with nvfortran


## [0.3.1] — 2026-12-17
### Fixed
- A file fails by what failed, not by the number of ranks


## [0.3.0] — 2026-12-17
### Added
- Read and write parts of datasets

- **mpi**: Abandon, declared text, and no superblock on unfinished files


### Documentation
- **api**: The map of the official API


## [0.2.0] — 2026-12-17
### Added
- Declare a dataset, write its data later

- **mpi**: One file written by all the ranks

- **mpi**: Compressed datasets in parallel


### Documentation
- **identity**: Ireko no sumi in Neon Chitose

- **authors**: Claude, Omniscient Code Oracle & Tireless Rubber Duck

- **gallery**: Three examples of the tutorial, as the HDF5 tools see them


### Performance
- **mpi**: No sync before close; parallel HDF5 as the yardstick


## [0.1.2] — 2026-12-16
### Fixed
- Write and read sections of arrays with nvfortran


## [0.1.1] — 2026-12-16
### Documentation
- The first version is released


### Fixed
- **installer**: The FoBiS build is not refused at random


## [0.1.0] — 2026-12-16
### Added
- Scaffold HDFor, HDF5 files in pure Fortran

- Byte store, encoding, checksums and errors

- Open HDF5 files and list their groups

- Read datasets and attributes

- Write HDF5 files

- Write groups, attributes and text

- Read chunked and compressed datasets

- Write chunked and compressed datasets


### Documentation
- **contract**: The part of HDF5 read and written

- Tutorial, cookbook and reference


### Fixed
- Read datasets that can grow up to a limit

- **judges**: Give --expect-refused an explicit value


### Performance
- **reader**: Keep the metadata of large groups in memory



