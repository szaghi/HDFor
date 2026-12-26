<div align="center">

<picture>
  <source media="(prefers-color-scheme: dark)"  srcset="docs/public/logo-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/public/logo.svg">
  <img src="docs/public/logo.svg" alt="HDFor, Ireko no sumi: four lacquer boxes nested into one corner, each half the last, the dataset as the last cell in Neon Chitose" width="320">
</picture>

# HDFor

#### *HDF5 files from modern Fortran, without the HDF5 library*

### **H**ierarchical **D**ata **F**ormat in F**or**tran

> A reader and a writer of the HDF5 file format in standard Fortran: no C, no zlib, no module file of another compiler,
> and files that h5dump, h5py and ParaView open.

[![Version](https://img.shields.io/github/v/release/szaghi/HDFor?label=version)](https://github.com/szaghi/HDFor/releases)
[![CI](https://github.com/szaghi/HDFor/actions/workflows/ci.yml/badge.svg)](https://github.com/szaghi/HDFor/actions/workflows/ci.yml)
[![Matrix](https://github.com/szaghi/HDFor/actions/workflows/matrix.yml/badge.svg)](https://github.com/szaghi/HDFor/actions/workflows/matrix.yml)
[![Fortran](https://img.shields.io/badge/Fortran-modern-734f96?logo=fortran&logoColor=white)](https://fortran-lang.org)
[![License: GPL v3](https://img.shields.io/badge/license-GPL%20v3-blue)](LICENSE.gpl3.md)
[![License: BSD-2](https://img.shields.io/badge/license-BSD--2--Clause-blue)](LICENSE.bsd-2.md)
[![License: BSD-3](https://img.shields.io/badge/license-BSD--3--Clause-blue)](LICENSE.bsd-3.md)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue)](LICENSE.mit.md)

<div>
<table>
<tr>
<td><b>No HDF5 library</b><br><sub>Standard Fortran 2018, compiled with your program. No C library to build for each compiler and each MPI, no <code>hdf5.mod</code> tied to the compiler that wrote it. <a href="https://szaghi.github.io/HDFor/guide/installation">Installation</a></sub></td>
<td><b>Files every HDF5 tool opens</b><br><sub>What HDFor writes is read by six versions of the HDF5 library, from 1.8 to 2.3, h5py, ParaView and a reader that shares no code with them. <a href="https://szaghi.github.io/HDFor/guide/testing">Testing</a></sub></td>
</tr>
<tr>
<td><b>Older files and newer ones</b><br><sub>Both layouts that the HDF5 library has written over the years, symbol tables and checksummed headers, in either byte order. <a href="https://szaghi.github.io/HDFor/guide/contract">The contract</a></sub></td>
<td><b>Compression in Fortran</b><br><sub>Chunked datasets with shuffle, deflate, Fletcher-32, n-bit and scale-offset, read and written, with no zlib; szip, LZF and zstd read. <a href="https://szaghi.github.io/HDFor/guide/compression">Compression</a></sub></td>
</tr>
<tr>
<td><b>Errors, not crashes</b><br><sub>Damaged files and features outside the scope are refused by name: 20,000 files damaged on purpose, no crash. <a href="https://szaghi.github.io/HDFor/guide/errors">Errors</a></sub></td>
<td><b>Four compilers, two build systems</b><br><sub>Tested on every push with gfortran, nvfortran, ifx and LFortran; built with FoBiS or fpm. GPL v3, BSD or MIT, your choice. <a href="https://szaghi.github.io/HDFor/guide/installation">Installation</a></sub></td>
</tr>
</table>
</div>

<table>
<tr>
<td width="33%"><a href="https://szaghi.github.io/HDFor/guide/design"><picture><source media="(prefers-color-scheme: dark)" srcset="docs/public/figures/architecture-dark.svg"><img src="docs/public/figures/architecture.svg" alt="The layers of HDFor: a program calls hdf5_file by path; a reader and a writer turn the calls into the structures of the format; filters in Fortran compress; four stores hold the bytes: a file, memory, an image of a file being written, MPI-IO"></picture></a><br><sub><b>No library under it</b>: from the calls of a program to the bytes of the file, all Fortran</sub></td>
<td width="33%"><a href="https://szaghi.github.io/HDFor/reference/api-map"><picture><source media="(prefers-color-scheme: dark)" srcset="docs/public/figures/coverage-dark.svg"><img src="docs/public/figures/coverage.svg" alt="The 642 routines of the official HDF5 API by module: 259 have a call of HDFor today, the others a reason in the map, most of them the property lists and identifiers HDFor does without"></picture></a><br><sub><b>The official API, mapped</b>: 259 of 642 routines have a call, the others a reason</sub></td>
<td width="33%"><a href="https://szaghi.github.io/HDFor/guide/performance"><picture><source media="(prefers-color-scheme: dark)" srcset="docs/public/figures/speed-dark.svg"><img src="docs/public/figures/speed.svg" alt="The time of HDFor against the HDF5 library 2.3.0 in the same program: 0.92 to 0.95 for large datasets, 0.36 and 0.39 for 100,000 small ones, 0.65 and 0.93 for one file from 7 MPI ranks"></picture></a><br><sub><b>As fast as the library, or faster</b>: the same datasets, the same program</sub></td>
</tr>
</table>

**[Full documentation](https://szaghi.github.io/HDFor/)**: [start](https://szaghi.github.io/HDFor/guide/) · [tutorial](https://szaghi.github.io/HDFor/tutorial/) · [cookbook](https://szaghi.github.io/HDFor/cookbook/) · [reference](https://szaghi.github.io/HDFor/reference/) · [API](https://szaghi.github.io/HDFor/api/)

</div>

---

## Quick start

```bash
git clone https://github.com/szaghi/HDFor && cd HDFor
fobis fetch                                                   # PENF and zip-fortran, into src/third_party/
fobis build --mode static-gnu                                 # lib/gnu/static/libhdfor.a
fobis build --mode tests-gnu && bash scripts/run_tests.sh     # the test programs
```

or with the one-line installer, into `~/.local`:

```bash
curl -fsSL https://github.com/szaghi/HDFor/releases/latest/download/install.sh | bash
```

as a FoBiS dependency, in the `fobos` of your project (then `fobis fetch && fobis build`):

```ini
[dependencies]
deps_dir = src/third_party
PENF        = https://github.com/szaghi/PENF :: branch=master                        # HDFor's own dependencies:
zip-fortran = https://github.com/jacobwilliams/zip-fortran :: tag=0.8.1 :: use=sources # fobis fetch is not transitive
HDFor       = https://github.com/szaghi/HDFor :: branch=main
```

or as an fpm dependency, in your `fpm.toml`:

```toml
[dependencies]
HDFor = { git = "https://github.com/szaghi/HDFor", branch = "main" }
```

Write an array and read it back:

```fortran
use hdfor, only : hdf5_file
use penf, only : R8P
implicit none
type(hdf5_file)        :: file                        !< The file.
real(R8P)              :: pressure(4,3) = 101325._R8P !< A field.
real(R8P), allocatable :: again(:,:)                  !< The same, read back.

call file%create('results.h5')
call file%write('/fields/pressure', pressure)                 ! the group is made by the path
call file%write('/fields/pressure', 'Pa', attribute='unit')
call file%close

call file%open('results.h5')
call file%read_allocatable('/fields/pressure', again)
call file%close
print '(A,2(1X,I0),A,F9.1)', 'shape', shape(again), ', mean', sum(again) / size(again)
```

The [tutorial](https://szaghi.github.io/HDFor/tutorial/) goes on from here, and the [cookbook](https://szaghi.github.io/HDFor/cookbook/) has
recipes for h5py, ParaView and programs that use `hdf5.mod`. The [reference](https://szaghi.github.io/HDFor/reference/)
lists every call, and the [feature map](https://szaghi.github.io/HDFor/guide/features) what is covered.

## Status

Version 1.0 reads and writes what the [feature map](https://szaghi.github.io/HDFor/guide/features) lists; the branch `main`
adds walking a file, deleting and moving objects, a reader while the writer runs (SWMR), n-bit and scale-offset, and data kept
in other files ([changelog](https://szaghi.github.io/HDFor/guide/changelog)). The ranks of an MPI program write
[one file together](https://szaghi.github.io/HDFor/guide/parallel), each dataset owned by one rank or shared by all; what comes
next is in the [plan](https://github.com/szaghi/HDFor/issues/4). HDFor is not a product of The HDF Group, which makes HDF5 and its library.

## Authors

**[Stefano Zaghi](https://github.com/szaghi)** · stefano.zaghi@gmail.com
> *Chief Yak Shaver & Serial Library Resurrector* — found that the HDF5 file format has a public specification, and took it as an invitation

**[Claude](https://claude.ai)** (Anthropic)
> *Omniscient Code Oracle & Tireless Rubber Duck* — AI pair programmer; reads the HDF5 specification for pleasure, byte
> order included, yet needed MOTIOn to notice that v0.1.1, built by nvfortran, wrote the neighbours of a section in its
> place; spent the night proving the compiler guilty, and it was

## License

HDFor is available under your choice of license:

| License | SPDX | File |
|---|---|---|
| GNU General Public License v3 | `GPL-3.0-or-later` | [LICENSE.gpl3.md](LICENSE.gpl3.md) |
| BSD 2-Clause | `BSD-2-Clause` | [LICENSE.bsd-2.md](LICENSE.bsd-2.md) |
| BSD 3-Clause | `BSD-3-Clause` | [LICENSE.bsd-3.md](LICENSE.bsd-3.md) |
| MIT | `MIT` | [LICENSE.mit.md](LICENSE.mit.md) |

Deflate comes from [zip-fortran](https://github.com/jacobwilliams/zip-fortran) by Jacob Williams, a dependency fetched by the build
system (tag 0.8.1), under its [BSD 3-Clause license](LICENSES/zip-fortran-BSD-3-Clause.txt).

© [Stefano Zaghi](https://github.com/szaghi)
