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
| n-bit | keeps the bits of the precision of each element (an integer of 12 bits in 2 bytes) | yes, of numbers | no |
| scale-offset | keeps of each element, less the least of its chunk, the bits that the greatest needs; reals rounded to decimal digits first: lossy | yes | no |
| LZF (32000) | compresses, fast: h5py's and PyTables' | yes | no |
| zstd (32015) | Zstandard, of hdf5plugin and the HDF Group's plugins | yes | no |

Blosc (32001), bitshuffle (32008) and the other plugins are refused, by name or number. A chunk that was never written gives the
fill value of the dataset. Every filtered dataset of the [corpus](./testing#the-corpus) and of `src/tests/files/filters.h5`
(every width, both byte orders, every option, `hdfor_test_filters`) is read as h5py reads it, and damaged chunks are refused or
read, never a crash (`scripts/fuzz.py`).

The chunks of a dataset are listed by an index, and HDF5 has several. HDFor reads that of the older formats and, of the new one, those
of the datasets with a fixed shape or able to grow up to a limit. One that can grow without limit, written in the new format
(`libver='latest'` in h5py), is refused; the same in the format that h5py and the library use unless told otherwise is read.

::: warning What a checksum covers
The index of the older formats has no checksum. Fletcher-32 finds a damaged chunk, but a damaged index can make chunks
disappear: their elements have then the fill value, for HDFor and for every other reader. HDFor refuses an index whose chunks are out of
order, out of the dataset, or without a filter they must have.
:::
