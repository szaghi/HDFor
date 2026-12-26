---
title: Changing a file
---

# Changing a file

A file that is there, opened with `action='readwrite'`: what can be added, grown, deleted, moved and compacted,
and datasets and groups copied from this file or from another one.

## Changing a file

A file that exists, written by HDFor or by the HDF5 library, is opened with `action='readwrite'` to add to it: groups, datasets,
attributes, anywhere in its tree; an attribute is deleted with `delete`, and replaced by deleting it and writing it again;
objects are deleted and moved ([Deleting, moving, compacting](#deleting-moving-compacting)).

```fortran
call f%open('run.h5', error, action='readwrite')
call f%write('/results/step_200/pressure', p, error)
call f%delete('/results', error, attribute='last_step')      ! replaced: deleted, written again
call f%write('/results', 200_I4P, error, attribute='last_step')
call f%close(error)
```

What was there and what is added are read before the file is closed ([Reading a file being
written](/guide/live#reading-a-file-being-written)).

Nothing there before is written over: what is added goes after the end of the file, and so do the new headers of the groups
that get a link or whose attributes change, their other messages and links copied (their attributes then in the header,
dense ones too), and of the groups above them; the superblock, last, leads to them. A
program killed while it changes a file leaves it as it was at the last `flush` or `close`, or after. The space of the headers
replaced is not used again. `scripts/check_killed_change.sh` kills, at 100 moments drawn at random, a program that changes a
file step after step: every file reads, with h5py, as it was after the last step done, or one step later, never half a step.

One kind of object is the exception: a dimension scale, or a dataset with scales, that changes keeps its address, because
the other datasets point to it by that address (their `DIMENSION_LIST`, the `REFERENCE_LIST` of the scales; netCDF-4 finds
its dimensions so). The first block of its header is written again in place, at the end of the `flush` or the `close`, after
the messages it now leads to, as the HDF5 library does: the references of the other datasets stay right. A program killed
during those last few writes can leave some of these objects of a step changed and others not yet. An object that a
reference of another kind points to (written by `write_references`, or by the library) is not known as such until every
dataset is read: it gets a new header when it changes, and those references keep leading to the old one.

A group with an external link, a shared attribute, an attribute larger than 64 kB and a file with a
user block are not changed.

A dataset there before grows through its handle, as one written by HDFor: `d = f%dataset(path)`, then `f%append(d, x)` or
`f%extend(d, dims)`, if it is in chunks with room along its last dimension in its `max_dims`, of a kind HDFor writes, and its
chunks laid out as HDFor lays them out (the dimensions before one whole, those after it of one element: a time series
written by HDFor is) and filtered as HDFor filters them, or not at all. Its last chunk, if filled in part, is read and filled
on; the index of its chunks is written again, as HDFor writes it (layout 3, a version 1 B-tree). Unsigned integers (as
VTKHDF's `Types`) grow too: what is appended is written as they are written (`unsigned=.true.`).

### Deleting, moving, compacting

::: info Not in version 1.0.0
Deleting objects, `move` and `compact` are on the branch `main`, for the next release; deleting an attribute is in 1.0.0 ([changelog](./changelog)).
:::

```fortran
call f%delete('/results/step_100', error)                    ! a group, with all it holds
call f%move('/results/step_200', '/archive/step_200', error)  ! the groups above it made
call f%move('/results', 'final', error, attribute='last')     ! an attribute renamed
call compact('run.h5', 'run_compact.h5', error)              ! the file written again without the space nothing uses
```

- `delete(path)` deletes the link to an object: a group with all it holds. The root is not deleted.
- `move(path, to)` moves an object, with all it holds, to another path, in the same group or another (the groups above it
  made; not into itself). It keeps its header, and its address: the references to it stay right. With `attribute`, it
  renames the attribute to `to`.
- What an object deleted took, and the old headers of what changed, are not used again: HDFor never writes over what the
  last `flush` or `close` left, so that a program killed while it changes a file leaves it whole. `compact(filename,
  compacted)` writes the file again into another, every object copied (as `copy` copies them), the links of the root and
  its attributes, as h5repack does; `filename` is not changed: rename `compacted` over it.

In a file of one rank. `hdfor_test_changes_random` changes a file 1,000 times at random (datasets added, deleted, moved;
groups deleted; attributes written, renamed), in 100 sessions: the file holds what its model holds, and compacted it is no
larger than 1.2 times the same content written once:

| | Bytes |
|---|---|
| after the 1,000 changes | 902,982 |
| compacted | 12,434 |
| the same content written once | 12,434 |

## Copies

`copy` copies a dataset in the same file: a dataset of its own, its data copied (compressed chunks as they are), its
attributes too, the groups above the copy made. It works while a file is written and in a file changed, on datasets of HDFor
and of the library, whatever their layout; what was added before is written first, as by `flush`. A group is not copied yet,
nor a dataset whose elements lead elsewhere (variable length, references) or may (compound, array), nor in a file written by
several ranks: each is refused by name.

From another file open to be read, `copy(path, to, error, source=g)` copies a dataset or a group with all it holds: its groups
(those that keep the order of creation keep it), datasets (their data as they are, compressed chunks too), attributes and
soft links (their paths as they are: a link to an absolute path leads, in the copy, to that path of this file). VTKFortran
copies so the `/VTKHDF` group of a file into a block of a multiblock file. Text of variable length is not copied yet, nor a
dataset with filters HDFor does not read.

```fortran
call f%copy('/steps/step_200/pressure', '/initial/pressure', error)

call g%open('part_1.vtkhdf', error)
call f%copy('/VTKHDF', '/VTKHDF/Block_1', error, source=g)
call g%close(error)
```
