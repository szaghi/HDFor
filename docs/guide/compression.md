---
title: Compression
---

# Compression

## Reading

A dataset in chunks is read like any other: `read` and `read_allocatable` find the chunks, decompress them and put each where it
belongs. Nothing has to be asked or said.

HDFor takes back the three filters that HDF5 has always had:

| Filter | What it does |
|---|---|
| shuffle | gathers the first bytes of all the elements, then the second ones, and so on: close numbers then compress better |
| deflate | compresses, as gzip |
| Fletcher-32 | adds a checksum to each chunk |

The others, szip, LZF, nbit, scale-offset and those of plugins, are refused by name. A chunk that was never written gives the fill value
of the dataset.

The chunks of a dataset are listed by an index, and HDF5 has several. HDFor reads that of the older formats and, of the new one, those
of the datasets with a fixed shape. A dataset that can grow, written in the new format (`libver='latest'` in h5py), is refused;
the same in the format that h5py and the library use unless told otherwise is read.

::: warning What a checksum covers
The index of the older formats has no checksum. Fletcher-32 finds a damaged chunk, but a damaged index can make chunks
disappear: their elements have then the fill value, for HDFor and for every other reader. HDFor refuses an index whose chunks are out of
order, out of the dataset, or without a filter they must have.
:::
