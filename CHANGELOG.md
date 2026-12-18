# Changelog

All notable changes to this project are documented here.
Versions follow [Semantic Versioning](https://semver.org/).
Format follows [Keep a Changelog](https://keepachangelog.com/).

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



