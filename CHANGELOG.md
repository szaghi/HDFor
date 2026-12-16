# Changelog

All notable changes to this project are documented here.
Versions follow [Semantic Versioning](https://semver.org/).
Format follows [Keep a Changelog](https://keepachangelog.com/).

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



