---
title: Testing
---

# Testing

Two questions, two sets of tests: does HDFor read what others write, and do others read what HDFor writes? A file that
HDFor writes and reads back proves neither, because one misreading of the specification would serve both halves.

## The reference files

`src/tests/files/` holds files written by h5py, one for each superblock of the format (0, 2 and 3), with the same
objects: every kind, rank and byte order, groups of 1 to 1,000 links, nested groups, soft links, text, attributes, and what
HDFor refuses by name. `scripts/make_files.py` writes them and tells the formula of their values, which the Fortran tests
compute again. `chunks_*.h5` hold datasets in chunks, with each index and filter; `chunks_limits.h5` those that can grow up to a limit;
`shared_version1.h5` a datatype told as HDF5 1.4 did.

`src/tests/files/bad/` holds files every careful reader refuses:

| File | What is wrong |
|---|---|
| `changed_byte.h5` | one byte of the root group's header, so that its checksum fails |
| `wrong_heap_id.h5` | the heap that holds the links declares offsets of 5 bytes, which do not fit its identifiers of 7 |
| `unknown_message.h5` | three datasets whose headers hold a message of type 9, which no reader understands: without flags (read), with bit 3 (refused when the file is opened to be changed), with bit 7 (refused) |
| `damaged_messages.h5` | a fill value longer than its message, new and old, and a layout of version 2 of dimensionality 0, as in the HDF5 library's own test files (CVE-2018-11206, `h5stat_err_old_*`); a sound layout of version 2 beside them |

The last two are written by `scripts/make_files.py unknown_message` and `damaged_messages`, which change the bytes of a file
h5py writes; the HDF5 library refuses what HDFor refuses in them.

## The judges

`scripts/judge.py` reads a file with three readers, each in an environment of its own under `build/judges`, and compares
names, shapes, kinds and values:

```bash
python3 scripts/judge.py src/tests/files/*.h5                                          # all agree
python3 scripts/judge.py --expect-refused=pyfive src/tests/files/bad/wrong_heap_id.h5  # pyfive must refuse it
```

| Judge | Reads through |
|---|---|
| h5py 3.11 | the HDF5 library 1.14.2 |
| h5py 3.16 | the HDF5 library 2.0.0 |
| pyfive 1.3.1 | its own code, in Python |

The third is there because the HDF5 library is a lenient judge. Files with the wrong heap identifier of the table above,
from 5 to 5,000 datasets, gave these answers:

| Reader | Answer |
|---|---|
| h5dump 1.10.10, 1.14.6, 2.3.0 | exit status 0 |
| h5py 3.11 | reads those of 5, 1,000 and 5,000 datasets; on those of 10 to 200 it crashes or refuses |
| h5py 3.16 | refuses those of 10 to 40 datasets, reads those of 200 to 5,000; reads that of 5 in one run and refuses it in the next |
| pyfive | refuses every one |

The library reads past the end of the field, and what it finds there decides. No test of HDFor rests on it alone.

The files that the tests write go through the same readers, and so does what a killed program leaves:

```bash
fobis build --mode tests-gnu && bash scripts/judge_written.sh
bash scripts/check_killed.sh
bash scripts/check_large.sh        # datasets above 4 GB; it takes 9 GB of memory
```

Where the HDF5 library has written a file of the same values, its own `h5diff` compares the two (`scripts/check_h5diff.sh`).

The readers that have read what HDFor writes, and found the right values in it (2026-12-15 to 2026-12-24):

| Reader | Version | How |
|---|---|---|
| h5py on the HDF5 library | 1.14.2, 2.0.0 | `scripts/judge_written.sh`, 16 files, as gfortran, nvfortran, ifx and LFortran write them; their dimension scales by `H5DSis_attached` (`check_attached.py`) |
| pyfive | 1.3.1 | the same |
| `scripts/walk.py` | | every checksum of the same files, and the contract |
| h5diff | 1.10.10, 1.14.6, 2.3.0 | 42 datasets against their twins, and a file of 40 fields of a flow solver |
| h5dump | 1.8.20 | the same 16 files, dumped whole (`check_old_readers.sh`) |
| h5dump | 1.10.10 | all the datasets of a file of 100,000 listed, attributes of 64 kB |
| netCDF4-python on netCDF-C | 1.7.6 on 4.10.1 | the dimension scales of `hdfor_test_write_scales` (`check_scales.py`) |
| h5py in SWMR mode | 1.14.2, 2.0.0 | a series polled 1,000 times while HDFor writes it (`check_swmr.sh`) |
| ParaView | 6.1.1 | a field through an XDMF |

The files of the tests are the same, byte by byte, whether gfortran, nvfortran or ifx compiled the program, all but one:
`hdfor_written_compression.h5` holds values of `sin`, which the libraries of the compilers round differently (2026-12-24).
The CI judges the files as each compiler writes them (`scripts/ci/matrix.sh`), since a compiler can make HDFor write a file
wrong and read it back as it wrote it: built by nvfortran, version 1.0.0 put the entries of `REFERENCE_LIST` one byte
further on (B22 in [the compiler bugs](https://github.com/szaghi/HDFor/issues/3)).

## Walking a file

`scripts/walk.py` follows a file from the superblock to the last heap block with Python's standard library alone, checks
every checksum, and with `--contract` compares the structures it meets with [the contract](./contract). It finds the wrong
heap identifier too. Two parsers written apart from each other and from the HDF5 library, pyfive and this one, are what the
tests of the writer rest on.

## Files nobody made for the tests

`scripts/compare_h5py.py` reads every dataset of a directory of files with HDFor and with h5py and compares them bit by bit:

```bash
fobis build --mode tools-gnu
build/judges/h5py-3.16/bin/python scripts/compare_h5py.py ~/runs
```

On the 2,186 files (20 GB) of the working tree of a flow solver, written by several versions of the HDF5 library over the years, the
439,815 datasets are equal, read with gfortran, nvfortran and ifx.

The source tree of the HDF5 library (`hdf5-develop`) has 1,176 files, 1,049 of which h5py opens. In the 1,036 compared before
1.0 (2026-12-15), the 1,771 datasets that HDFor read were equal to h5py's; it refused 1,751 by name, most of them compound,
unsigned or references, which it reads now. This comparison found that datasets able to grow up to a limit were read wrongly:
that is what `chunks_limits.h5` is for.

Run again on the branch `main` (2026-12-25), on 1,178 files: 2,289 datasets equal, 1,172 read but not compared (kinds the
dump does not write out: compounds, unsigned integers, text, references), 153 refused by name (plugins, files not found,
selections of virtual datasets without limit, an image of the metadata cache, damage on purpose), and no problem; 149 files
h5py does not open or list, and HDFor refuses 105 of them too. A first run of the same day reported 418 problems, sorted out
so:

| Problems | What they were | Now |
|---|---|---|
| 94 shapes, 93 values | the dump tool wrote an array element as one number but moved on by its whole size, so every dataset after it was compared at the wrong place | the tool reads as `read` does, the script compares an element's numbers as more dimensions, opaque data as bytes |
| 124 paths | links that form a loop: HDFor and the script broke them at different places, the same datasets by other names | matched by object |
| 107 files | refused whole by HDFor: 105 that h5py does not open either, 2 with an image of the metadata cache | counted with those h5py does not open, or refused by name |
| 12 datasets | read by HDFor where the format says to refuse them: a message no reader may ignore (`tbogus.h5`), a fill value longer than its message (CVE-2018-11206, CVE-2018-14460), a layout of dimensionality 0 | refused, as the library refuses them (`bad/unknown_message.h5`, `bad/damaged_messages.h5`) |


## The corpus

What the ecosystem writes, made again at every push (the `corpus` job of the Judges workflow) by `scripts/make_corpus.py`,
each writer in an environment of its own with pinned versions, the way its users write files: groups, attributes,
numbers of every width and byte order, chunked and compressed datasets, datasets that grow, text, compounds and
enumerations, and the files of the ecosystem's own conventions:

```bash
python3 scripts/make_corpus.py --check       # make the files again: the same bytes as scripts/corpus.json
python3 scripts/make_corpus.py               # into build/corpus, the manifest written anew
build/corpus_venvs/filters/bin/python scripts/compare_h5py.py build/corpus   # h5py with hdf5plugin
```

| Writer | Versions | Files |
|---|---|---|
| h5py, by default and with `libver='latest'` | h5py 3.11.0, HDF5 1.14.2 | `h5py-3.11/default.h5`, `latest.h5` |
| h5py, by default and with `libver='latest'` | h5py 3.16.0, HDF5 2.0.0 | `h5py-3.16/default.h5`, `latest.h5` |
| netCDF4-python, netCDF-4 and its classic model | netCDF4 1.7.6, netCDF 4.10.1, HDF5 2.2.0 | `netcdf4/netcdf4.nc`, `netcdf4_classic.nc` |
| PyTables, compressed by zlib and by Blosc | PyTables 3.11.1, HDF5 1.14.6 | `pytables/pytables.h5`, `pytables_blosc.h5` |
| VTK's VTKHDF writer (image data, unstructured grid) | VTK 9.7.3 | `vtk/image.vtkhdf`, `unstructured.vtkhdf` |
| h5py with hdf5plugin: LZF, szip, scale-offset, n-bit, zstd, Blosc, bitshuffle | h5py 3.16.0, hdf5plugin 7.1.0 | `filters/filters.h5` |
| JLD2, in Docker | Julia 1.11.7, JLD2 0.6.3 | `jld2/jld2.jld2` |

Timestamps are turned off where the writer allows it, so that each file is the same, byte for byte, every time it is
made. VTK's writer keeps a modification time: its two files are kept in the repository (`src/tests/files/corpus/vtk`, made
anew with `--refresh --writers vtk`).

What HDFor reads of the corpus: every dataset, by `compare_h5py.py`: numbers read
equal to h5py's, bit for bit; text, compounds, enumerations, complex numbers and sequences read without error, which
the script does not compare; and those HDFor refuses, by name.

| File | Equal to h5py | Read, not compared | Refused |
|---|---|---|---|
| `h5py-3.11/default.h5`, `latest.h5`, `h5py-3.16/default.h5`, `latest.h5` | 15 each | 5 each | — |
| `netcdf4/netcdf4.nc`, `netcdf4_classic.nc` | 7, 5 | 1, 0 | — |
| `pytables/pytables.h5` | 3 | 2 | — |
| `pytables/pytables_blosc.h5` | 1 | 1 | 3: the filter 32001 (Blosc) |
| `vtk/image.vtkhdf`, `unstructured.vtkhdf` | 1, 9 | 0, 1 | — |
| `filters/filters.h5` | 6 | 0 | 2: Blosc, bitshuffle |
| `jld2/jld2.jld2` | 4 | 1 | — |

In all, 96 datasets equal, 26 read and not compared, 5 refused (the filters of plugins other than LZF and zstd), none read
otherwise than h5py reads it. The corpus
found that HDF5 2.0, with `libver='latest'`, writes the layout of a filtered dataset in chunks in a version 5 of its
message (the size of a chunk in 8 bytes in the index), and compounds and enumerations in a version 5 of the datatype:
HDFor reads both (`chunks_layout5.h5`, `hdfor_test_chunks`).

## Damaged files

```bash
fobis build --mode tools-gnu-debug
python3 scripts/fuzz.py --cases 20000
python3 scripts/fuzz.py --as-they-are /path/to/hdf5-develop
```

The results are in [Errors](./errors#damaged-files); every push runs 2,000 cases.

## Modes, variables and scripts

The build modes of `fobos` (`fobis build --lmodes`):

| Mode | What it builds |
|---|---|
| `static-gnu`, `shared-gnu`, `static-nvf`, `shared-nvf`, `static-intel`, `shared-intel`, `static-lfortran` | the library, static or shared, with gfortran, nvfortran, ifx or LFortran, into `lib/` |
| `tests-gnu`, `tests-nvf`, `tests-intel`, `tests-lfortran` | the tests, optimised, into `exe/` |
| `tests-gnu-debug`, `tests-nvf-debug`, `tests-intel-debug` | the tests with every check of the compiler on |
| `tests-gnu-coverage` | the tests instrumented for coverage: `fobis rule --ex makecoverage` builds and runs them, then `scripts/compute-coverage.sh` writes `docs/public/coverage.json` |
| `tools-gnu`, `tools-nvf`, `tools-intel` | the programs of the check and benchmark scripts, into `build/` |
| `tools-gnu-debug` | the same with every check on, for `scripts/fuzz.py` |
| `tests-gnu-mpi`, `tests-nvf-mpi`, `tests-intel-mpi` | the tests of [one file of all the ranks](./parallel), into `exe-mpi/` |
| `tests-gnu-debug-mpi` | the same, gfortran with every check on |

The variables the tests and benchmarks read:

| Variable | Read by | What it does |
|---|---|---|
| `HDFOR_TEST_OUTPUT` | the tests | the directory their files go to and stay in, for the judges; unless told they go to the current one and are deleted |
| `HDFOR_TEST_LARGE` | `hdfor_test_slabs`, `hdfor_test_mpi_owned`, `hdfor_test_mpi_deflate` | set (to anything): datasets of 256 MiB to 2 GB, to see the memory a rank takes |
| `HDFOR_TEST_NODES_BLOCKS` | `hdfor_test_mpi_nodes` | blocks of each rank (2 unless told) |
| `HDFOR_TEST_NODES_ALIGNED` | `hdfor_test_mpi_nodes` | `1`: only the files aligned to the pages ([MPI-IO and file systems](./mpi-io#how-to-check-a-machine)) |
| `HDFOR_BENCH_FRESH` | `hdfor_bench_mpi` | `1`: the library's file deleted before it is created, as HDFor deletes its own |
| `HDFOR_BENCH_LIBRARY` | `hdfor_bench_mpi` | `0`: HDFor alone, without parallel HDF5 |
| `HDFOR_BENCH_SIZE_AT_CLOSE` | `hdfor_bench_mpi` | `0`: `mpi_store(comm, size_at_close=.false.)` |
| `HDFOR_TRACE_DIR`, `HDFOR_TRACE_MATCH` | `scripts/posix_trace.c` | where the timed system calls of each rank go; the files followed (`.h5` unless told) |
| `HDF5_ROOT` (or `HDF5_DIR`) | the scripts that use the HDF5 library | its installation: built by the same compiler for `bench.sh`, parallel for `bench_mpi.sh`, `bench_mpi.slurm`, `bench_series.sh`; `gallery.sh` takes `h5ls` and `h5dump` from its `bin/` |

The scripts, in `scripts/`:

| Script | What it does |
|---|---|
| `run_tests.sh` | runs the suite: `--exe-dir exe-mpi --np 7` for the MPI tests |
| `judge.py`, `judge_written.sh` | read files with three readers and compare them; the files the tests write ([The judges](#the-judges)) |
| `walk.py` | walks a file with Python alone, every checksum; `--contract` against [the contract](./contract), `--written` its Written column too; `--map` the structures by address |
| `make_files.py`, `make_references.c` | write the reference files of the tests, with h5py and with the HDF5 library's C API |
| `check_h5diff.sh` | the files of HDFor against those of the library from the same values, by `h5diff` |
| `check_change.py`, `check_grow.py`, `check_kinds.py`, `check_links.py`, `check_slabs.py`, `check_vlen.py` | read with h5py what the test of the same name writes |
| `check_compression.py` | what HDFor compresses against what h5py makes of the same field: bytes and speed |
| `check_killed.sh`, `check_killed_change.sh`, `check_killed_change.py` | a program killed while it writes or changes a file: the file refused, or read as at its last step |
| `check_large.sh` | files above 4 GB and transfers above 2 GB (9 GB of memory) |
| `compare_h5py.py` | every dataset of many files read by HDFor and by h5py, bit by bit ([Files nobody made](#files-nobody-made-for-the-tests)) |
| `make_corpus.py` | the corpus: files of h5py, netCDF-4, PyTables, VTK, hdf5plugin and JLD2, made again, against their manifest ([The corpus](#the-corpus)) |
| `check_scales.py` | the dimension scales that `hdfor_test_write_scales` writes, read by h5py and by netCDF4-python (netCDF-C) |
| `check_visit.py` | `visit` and `info` against h5py, on any files (the reference files, the corpus): the objects in the order of `visititems`, their addresses, links, attributes, bytes and offsets (`hdfor_tool_visit`) |
| `check_swmr.sh` | a writer that grows a series with `swmr=.true.` and three readers polling it as processes of their own: HDFor (`hdfor_tool_swmr_read`) and h5py in SWMR mode with HDF5 1.14 and 2.0 (`check_swmr_h5py.py`); no poll reads a state it cannot read |
| `check_bits.py` | the n-bit and scale-offset datasets `hdfor_test_filters` writes (`hdfor_written_bits.h5`), read by h5py as the library's own of the same values with the same filter, and within the rounding asked |
| `figures.py` | the figures of the pages, SVG, light and dark: the layers of the library, the API map by module, the times against the HDF5 library (every number found in [Performance](./performance) or it stops), the bytes of a file by address (`walk.py --map`); `--check` compares them with those on disk; run by `docs_examples.sh` |
| `check_attached.py` | the dimension scales of any file, as the HDF5 library sees them: `H5DSis_attached` for every pair, and each `REFERENCE_LIST` as long as the datasets attached |
| `check_old_readers.sh` | the files of the tests that write, dumped whole by the h5dump of an older HDF5 (1.8.20) |
| `fuzz.py` | damaged files read: no crash, no hang ([Damaged files](#damaged-files)) |
| `check_api_map.py` | [the map of the official API](/reference/api-map) against the sources it maps |
| `bench.sh`, `bench_lookup.sh` | HDFor against the HDF5 library and h5py, serial ([Performance](./performance)) |
| `bench_mpi.sh`, `bench_mpi.slurm`, `bench_mpi.pbs`, `bench_series.sh`, `bench_replica.slurm` | one file of all the ranks, HDFor against parallel HDF5 and MPI-IO alone, on a machine, a Slurm or a PBS cluster ([Performance](./performance#parallel-files)) |
| `bench_gpu.sh`, `bench_gpu.slurm` | a GPU code's checkpoint written while the GPU computes, and an array written by MPI-IO from the GPU against copied to the host first; nvfortran ([Data on the GPU](./parallel#data-on-the-gpu)) |
| `map_damage.py`, `posix_trace.c`, `trace_summary.py` | where a file of several nodes differs and who wrote it; the system calls of every rank, timed ([How to check a machine](./mpi-io#how-to-check-a-machine)) |
| `docs_examples.sh`, `og_card.py` | the examples of the documentation built and run, their outputs and the images of the site regenerated |
| `check_landing.py` | the landing pages (README and the home page) against the family's common elements |
| `check_anchors.py` | every link to a part of a page (`./writing#text`, and the site's in the README) leads to a heading of that page, which VitePress does not check; run by `docs_examples.sh` |
| `install.sh`, `release.sh` | install the library ([Installation](./installation)); cut a release |
| `compute-coverage.sh` | the share of lines the tests run, from the `.gcda` files of `tests-gnu-coverage` |
