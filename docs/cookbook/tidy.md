---
title: Tidy a file
---

# Tidy a file

::: info Not in version 1.0.0
Deleting objects, `move` and `compact` are on the branch `main`, for the next release ([changelog](/guide/changelog)).
:::

A run kept everything: five steps, each with a field to keep and a scratch field nobody needs. Open the file to change
it, delete what goes, move what stays to a name that says what it is:

<<< @/examples/snippets/c_tidy-tidy.F90{fortran}

`delete` takes a dataset, an attribute (`attribute=`) or a group with all it holds; `move` takes an object, with all it
holds, to another path, the groups above it made, and keeps its address, so references to it stay right. With
`attribute=` it renames an attribute.

The file does not shrink: HDFor never writes over what the last `flush` or `close` left, so a program killed while it
changes a file leaves it whole, and the space of what was deleted stays where it was. `compact` writes the file again
without it, as `h5repack` does:

<<< @/examples/snippets/c_tidy-compact.F90{fortran}

<<< @/examples/output/tidy.txt{text}

The copy holds the same objects, data and attributes, in half the bytes here; after a thousand changes in a hundred sessions,
the test of [Deleting, moving, compacting](/guide/changing#deleting-moving-compacting) compacts 902,982 bytes into 12,434, the
size of the same content written once. Both work in a file of one rank.

The program: `docs/examples/src/c_tidy.F90`.
