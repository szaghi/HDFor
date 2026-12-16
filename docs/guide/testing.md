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

The readers that have read what HDFor writes, and found the right values in it (2026-12-15):

| Reader | Version | How |
|---|---|---|
| h5py on the HDF5 library | 1.14.2, 2.0.0 | `scripts/judge_written.sh`, 13 files |
| pyfive | 1.3.1 | the same |
| `scripts/walk.py` | | every checksum of the same files, and the contract |
| h5diff | 1.10.10, 1.14.6, 2.3.0 | 42 datasets against their twins, and a file of 40 fields of a flow solver |
| h5dump | 1.10.10 | all the datasets of a file of 100,000 listed, attributes of 64 kB |
| ParaView | 6.1.1 | a field through an XDMF |

The files of the tests are the same, byte by byte, whether gfortran, nvfortran, ifx or LFortran compiled the program.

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

The source tree of the HDF5 library (`hdf5-develop`) has 1,176 files, 1,049 of which h5py opens. In the 1,036 compared, the 1,771 datasets that HDFor
reads are equal to h5py's; it refuses 1,751 by name, most of them compound, unsigned or references. The other 13 have links that form a loop,
which the script follows without end. This comparison found that datasets able to grow up to a limit were read wrongly: that is what
`chunks_limits.h5` is for.

## Damaged files

```bash
fobis build --mode tools-gnu-debug
python3 scripts/fuzz.py --cases 20000
python3 scripts/fuzz.py --as-they-are /path/to/hdf5-develop
```

The results are in [Errors](./errors#damaged-files); every push runs 2,000 cases.
