<div align="center">

# HDFor

#### *HDF5 files from modern Fortran, without the HDF5 library*

### **H**ierarchical **D**ata **F**ormat in F**or**tran

> A reader and a writer of the HDF5 file format in standard Fortran: no C, no zlib, no module file of another compiler,
> and files that h5dump, h5py and ParaView open. In development: today it recognizes an HDF5 file, the rest is planned.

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
<td><b>Files every HDF5 tool opens</b><br><sub>Planned: what HDFor writes is read by several versions of the HDF5 library, h5py, ParaView and a reader that shares no code with them, in the tests. <a href="https://szaghi.github.io/HDFor/guide/features">Feature map</a></sub></td>
</tr>
<tr>
<td><b>Older files and newer ones</b><br><sub>Planned: both layouts that the HDF5 library has written over the years, symbol tables and checksummed headers, in either byte order. <a href="https://szaghi.github.io/HDFor/guide/features">Feature map</a></sub></td>
<td><b>Compression in Fortran</b><br><sub>Planned: chunked datasets with shuffle, deflate and Fletcher-32, with no zlib. <a href="https://szaghi.github.io/HDFor/guide/features">Feature map</a></sub></td>
</tr>
<tr>
<td><b>Errors, not crashes</b><br><sub>Every call that can fail returns a status. Planned: damaged files and features outside the scope refused by name. <a href="https://szaghi.github.io/HDFor/guide/features#outside-its-scope">Scope</a></sub></td>
<td><b>Four compilers, two build systems</b><br><sub>Tested on every push with gfortran, nvfortran, ifx and LFortran; built with FoBiS or fpm. GPL v3, BSD or MIT, your choice. <a href="https://szaghi.github.io/HDFor/guide/installation">Installation</a></sub></td>
</tr>
</table>
</div>

**[Full documentation](https://szaghi.github.io/HDFor/)**: [start](https://szaghi.github.io/HDFor/guide/) · [quick start](https://szaghi.github.io/HDFor/guide/quickstart) · [reference](https://szaghi.github.io/HDFor/guide/features) · [API](https://szaghi.github.io/HDFor/api/)

</div>

---

## Quick start

```bash
git clone https://github.com/szaghi/HDFor && cd HDFor
fobis fetch                                                   # PENF, into src/third_party/
fobis build --mode static-gnu                                 # lib/gnu/static/libhdfor.a
fobis build --mode tests-gnu && bash scripts/run_tests.sh     # the test programs
```

or, from the first release on, with the one-line installer, into `~/.local`:

```bash
curl -fsSL https://github.com/szaghi/HDFor/releases/latest/download/install.sh | bash
```

as a FoBiS dependency, in the `fobos` of your project (then `fobis fetch && fobis build`):

```ini
[dependencies]
deps_dir = src/third_party
PENF     = https://github.com/szaghi/PENF :: branch=master   # HDFor's own dependency: fobis fetch is not transitive
HDFor    = https://github.com/szaghi/HDFor :: branch=main
```

or as an fpm dependency, in your `fpm.toml`:

```toml
[dependencies]
HDFor = { git = "https://github.com/szaghi/HDFor", branch = "main" }
```

Is it an HDF5 file?

```fortran
use hdfor, only : hdf5_error, is_hdf5
type(hdf5_error) :: error

if (is_hdf5('results.h5', error=error)) then   ! the signature, at the start or after a user block
   print '(A)', 'an HDF5 file'
elseif (error%failed()) then
   print '(A)', trim(error%message)
endif
```

The [reference](https://szaghi.github.io/HDFor/guide/features) tells what works today and what is planned.

## Status

HDFor is in development. The [plan of the first version](https://github.com/szaghi/HDFor/issues/1) lists the steps to
the reader and the writer, with the test each must pass, and shows the progress. HDFor is not a product of The HDF
Group, which makes HDF5 and its library.

## Authors

**[Stefano Zaghi](https://github.com/szaghi)** · stefano.zaghi@gmail.com
> *Chief Yak Shaver & Serial Library Resurrector* — found that the HDF5 file format has a public specification, and took it as an invitation

## License

HDFor is available under your choice of license:

| License | SPDX | File |
|---|---|---|
| GNU General Public License v3 | `GPL-3.0-or-later` | [LICENSE.gpl3.md](LICENSE.gpl3.md) |
| BSD 2-Clause | `BSD-2-Clause` | [LICENSE.bsd-2.md](LICENSE.bsd-2.md) |
| BSD 3-Clause | `BSD-3-Clause` | [LICENSE.bsd-3.md](LICENSE.bsd-3.md) |
| MIT | `MIT` | [LICENSE.mit.md](LICENSE.mit.md) |

Deflate comes from [zip-fortran](https://github.com/jacobwilliams/zip-fortran) by Jacob Williams, copied in `src/lib/zip` under its
[BSD 3-Clause license](LICENSES/zip-fortran-BSD-3-Clause.txt).

© [Stefano Zaghi](https://github.com/szaghi)
