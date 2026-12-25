---
title: Compression
---

# Compression

## Writing

```fortran
call file%write('/pressure', pressure, compression=6)
```

`compression` is a level from 1, the fastest, to 9, the smallest; 0, or no argument, writes the data as they are. A compressed dataset goes in
chunks of at most 1 MB, through shuffle, deflate and Fletcher-32, so that damage is detected. A chunk that does not shrink is stored
as it is. Every HDF5 tool reads it, with no plugin. Single values and empty arrays have nothing to compress: the level is ignored for them.

### When not to

Compression is off unless asked, for a reason. These are the speeds of one process on a smooth field of 16 MB (2026-12-15, a machine in use),
`scripts/check_compression.py`:

| | Size | gfortran, write / read | nvfortran | ifx | h5py |
|---|---|---|---|---|---|
| as it is | 1 | 2455 / 3457 MB/s | 2117 / 2855 | 4313 / 3058 | |
| level 1 | 0.79 | 92 / 448 | 55 / 145 | 97 / 513 | 165 / 128 |
| level 6 | 0.77 | 77 / 461 | 33 / 151 | 81 / 535 | 141 / 113 |
| level 9 | 0.77 | 65 / 454 | 7 / 154 | 59 / 535 | 113 / 94 |

Writing is twenty to a hundred times slower, and double precision fields of a simulation lose a fifth of their size, because their last digits are
noise. It pays for data that are written once and kept or moved, for integers, and for single precision; not for the checkpoints of a run.
Level 1 takes nearly all there is to take. The bytes are those of h5py within 0.1 %; h5py writes twice as fast, and reads three times
slower, than HDFor built by gfortran. nvfortran makes slow code of deflate: avoid the high levels with it.

In a file written by all the ranks of an MPI program, each rank compresses the datasets it owns, and the chunks of a shared
dataset that its boxes fill; the chunks that several ranks fill are gathered to one of them first: [Parallel
files](./parallel#compression).

### Keeping only the bits that matter

::: info Not in version 1.0.0
Writing n-bit and scale-offset (`nbit=`, `scale_offset=`) is on the branch `main`, for the next release; reading them is in 1.0.0 ([changelog](./changelog)).
:::

Two filters of the HDF5 library store fewer bits of each number; every HDF5 tool reads them, with no plugin:

```fortran
call file%write('/material', material, nbit=12)              ! integers of 12 bits (they must fit), in their 2 or 4 bytes
call file%write('/temperature', t, scale_offset=3)           ! reals rounded to 3 decimal digits, each less the least
call file%write('/ids', ids, scale_offset=0, compression=6)  ! integers in the bits their spread needs; then deflate
call file%declare('/field', 0._R8P, dims, scale_offset=4)    ! declared, written by boxes or whole
```

- `nbit=n` keeps `n` bits of each integer (signed: from -2^(n-1); with `unsigned=.true.`, from 0): the datatype of the
  dataset says so, and the values must fit, else the write is refused. Not of reals.
- `scale_offset=d` keeps of each element, less the least of its chunk, the bits that the greatest needs: integers exactly
  (`d` bits, or as many as needed with 0), reals rounded to `d` decimal digits first (lossy: within half a unit of the last
  digit).
- With `compression=`, deflate follows (no shuffle: the bits are packed already), then Fletcher-32. A chunk that a filter
  does not shrink goes without it.

Of the arrays of numbers, written whole or declared; in a file of one rank, or by the owner of a dataset of several ranks (not
shared). On the test's data (`hdfor_test_filters`, `info(path)%storage`):

| Dataset | As it is | Written |
|---|---|---|
| 300 integers of 2 bytes, `nbit=12` | 600 bytes | 454 |
| 2,000 integers of 4 bytes, `scale_offset=0` | 8,000 | 4,275 |
| 1,000 reals of 8 bytes, `scale_offset=3` | 8,000 | 2,650 |
| 600 reals of 4 bytes, `scale_offset=2`, `compression=6` | 2,400 | 431 |

Each, read by h5py, equals what h5py reads of the same values written by the library with the same filter
(`scripts/check_bits.py`, HDF5 1.14 and 2.0), but for one choice: HDFor declares no fill value. With the default fill value
defined, the library writes a real that rounds to it as the fill value (0.004 at 2 digits becomes 0.0); HDFor keeps its
rounding (2.5e-5 for that value of the test).

## Reading

A dataset in chunks is read like any other: `read` and `read_allocatable` find the chunks, decompress them and put each where it
belongs. Nothing has to be asked or said.

HDFor takes back the filters that HDF5 has, and two of the plugins that the ecosystem uses most, each written in Fortran:

| Filter | What it does | Read | Written |
|---|---|---|---|
| shuffle | gathers the first bytes of all the elements, then the second ones, and so on: close numbers then compress better | yes | yes |
| deflate | compresses, as gzip | yes | yes |
| Fletcher-32 | adds a checksum to each chunk | yes | yes |
| szip | Adaptive Entropy Coding (CCSDS 121.0-B), as libaec decodes it: every width, either byte order, with and without its predictor | yes | no |
| n-bit | keeps the bits of the precision of each element (an integer of 12 bits in 2 bytes) | yes, of numbers | yes, of integers (`nbit=`) |
| scale-offset | keeps of each element, less the least of its chunk, the bits that the greatest needs; reals rounded to decimal digits first: lossy | yes | yes (`scale_offset=`) |
| LZF (32000) | compresses, fast: h5py's and PyTables' | yes | no |
| zstd (32015) | Zstandard, of hdf5plugin and the HDF Group's plugins | yes | no |

Blosc (32001), bitshuffle (32008) and the other plugins are refused, by name or number. A chunk that was never written gives the
fill value of the dataset. Every filtered dataset of the [corpus](./testing#the-corpus) and of `src/tests/files/filters.h5`
(every width, both byte orders, every option, `hdfor_test_filters`) is read as h5py reads it, and damaged chunks are refused or
read, never a crash (`scripts/fuzz.py`).

The chunks of a dataset are listed by an index, and HDF5 has several. HDFor reads every one: the B-tree of the older formats and,
of the new one, the single chunk, the implicit index, the fixed array (a fixed shape, or one that grows up to a limit), the
extensible array and the version 2 B-tree (a dataset that grows without limit, `libver='latest'` in h5py).

::: warning What a checksum covers
The index of the older formats has no checksum. Fletcher-32 finds a damaged chunk, but a damaged index can make chunks
disappear: their elements have then the fill value, for HDFor and for every other reader. HDFor refuses an index whose chunks are out of
order, out of the dataset, or without a filter they must have.
:::
