---
title: Installation
---

# Installation

A Fortran 2018 compiler is all it takes. [PENF](https://github.com/szaghi/PENF), the kinds, and
[zip-fortran](https://github.com/jacobwilliams/zip-fortran), deflate, are fetched by the build system.

| Compiler | Version | Where it is tested |
|---|---|---|
| GNU gfortran | 16.2 | CI: tests, coverage, examples, fpm |
| NVIDIA nvfortran | 26.9 | CI |
| Intel ifx | 2026.2 | CI |
| LFortran | 0.71 (development) | CI |

## FoBiS

```bash
git clone https://github.com/szaghi/HDFor && cd HDFor
fobis fetch                      # PENF and zip-fortran, into src/third_party/
fobis build --mode static-gnu    # lib/gnu/static/libhdfor.a, its modules in lib/gnu/static/mod/
```

| You want | Mode |
|---|---|
| the static library | `static-gnu`, `static-nvf`, `static-intel`, `static-lfortran` |
| the shared library | `shared-gnu`, `shared-nvf`, `shared-intel` |
| the tests, optimised | `tests-gnu`, `tests-nvf`, `tests-intel`, `tests-lfortran` |
| the tests, all checks on | `tests-gnu-debug`, `tests-nvf-debug`, `tests-intel-debug` |

Then compile your program against it:

```bash
gfortran -I lib/gnu/static/mod my_program.F90 lib/gnu/static/libhdfor.a -o my_program
```

Reals of 16 bytes (`real(R16P)`, IEEE binary128) are read and written where the compiler has them, gfortran, ifx and
LFortran: build HDFor and PENF with `-DPENF_R16P` (the `preproc` of a FoBiS mode). Without it `R16P` is `R8P`, as PENF
makes it, and reals of 16 bytes in a file are read into `R8P` with `convert=.true.`. The test modes of these three compilers
define it.

## As a FoBiS dependency

```ini
[dependencies]
deps_dir = src/third_party
PENF        = https://github.com/szaghi/PENF :: branch=master                        # HDFor's own dependencies:
zip-fortran = https://github.com/jacobwilliams/zip-fortran :: tag=0.8.1 :: use=sources # fobis fetch is not transitive
HDFor       = https://github.com/szaghi/HDFor :: branch=main
```

`fobis fetch` clones them; add `HDFor/src/tests/ HDFor/src/tests_mpi/ HDFor/docs/ HDFor/scripts/` and PENF's
(`PENF/src/tests/ PENF/docs/ PENF/scripts/`) and zip-fortran's (`zip-fortran/app/ zip-fortran/test/ zip-fortran/example/
zip-fortran/docs/`) to the mode's `exclude_dirs`, and `HDFor/src/mpi/` too in a mode without MPI.
A program whose ranks [write one file together](./parallel) builds with `mpi = True` and keeps `HDFor/src/mpi/`.

A `fobos` written for HDFor 0.8 or earlier needs the `zip-fortran` line: until then HDFor carried a copy of the modules,
now it fetches them ([szaghi/HDFor#2](https://github.com/szaghi/HDFor/issues/2)). Without it the build stops at
`hdfor_zlib.F90`, its `zip_*` modules unreachable. The tag must be HDFor's: the bytes of compressed files depend on it.
fpm, the installer and the release tarball need nothing: they bring zip-fortran by themselves.

## fpm

```toml
[dependencies]
HDFor = { git = "https://github.com/szaghi/HDFor", branch = "main" }
```

fpm fetches PENF and zip-fortran by itself.

## The one-line installer

```bash
curl -fsSL https://github.com/szaghi/HDFor/releases/latest/download/install.sh | bash
```

It builds the latest release with FoBiS or fpm (it asks, or `--build fobis|fpm`) and installs it into `~/.local`, usable through
pkg-config; `--help` lists the options.

## Tests

```bash
fobis build --mode tests-gnu-debug && bash scripts/run_tests.sh
```

`exe/` is shared by the test modes: run `fobis rule --ex clean` before you switch mode or compiler. The MPI modes
(`tests-gnu-mpi`, `tests-nvf-mpi`, `tests-intel-mpi`) build into `exe-mpi/`: `bash scripts/run_tests.sh --exe-dir exe-mpi --np 7`.
