---
title: Performance
---

# Performance

HDFor against the HDF5 library (2.3.0), in one program that does the same with each in turn, `src/bench/hdfor_bench.F90`. A file
holds blocks of 5 datasets of 38 x 38 x 38 reals of 8 bytes, contiguous. Times are from the opening of the file to its closing,
medians of 21 repetitions, one process, on a workstation in use (16 threads, WSL2, 2026-12-15).

## Reading

562 MB, 1,280 datasets, the file in the page cache:

| Compiler | Where | HDFor | HDF5 library | Difference |
|---|---|---|---|---|
| gfortran 16.2 | memory | 0.109 s | 0.115 s | -5 % |
| gfortran 16.2 | disk | 0.078 s | 0.085 s | -9 % |
| nvfortran 26.9 | memory | 0.109 s | 0.119 s | -9 % |
| nvfortran 26.9 | disk | 0.067 s | 0.076 s | -12 % |

## Finding names

10,000 names in a group of 100,000, with h5py for comparison (medians of 5):

| Group | HDFor | h5py 3.16 |
|---|---|---|
| symbol table, the older layout | 1.14 s | 1.54 s |
| fractal heap, the newer one | 0.13 s | 0.22 s |

## Do it again

```bash
HDF5_ROOT=/opt/hdf5 bash scripts/bench.sh read                 # gfortran; FAMILY=nvf for nvfortran
bash scripts/bench_lookup.sh
```

`HDF5_ROOT` is an HDF5 with its Fortran modules, built by the same compiler: the images of
[fortran-toolchains](https://github.com/szaghi/fortran-toolchains) have one.
