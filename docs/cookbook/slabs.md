---
title: Write and read a field by parts
---

# Write and read a field by parts

A field too large to hold whole is computed a slab at a time: `declare` gives it its place in the file, its handle takes the
slabs one by one. Read back, a box of it is all that is read.

<<< @/examples/snippets/c_slabs.F90{fortran}

<<< @/examples/output/c_slabs.txt{text}

The field is compressed: each chunk is compressed when its last element arrives. Memory holds the slab being written, the chunks
not yet complete and those compressed so far, which go to the file at `close` (without compression, each slab goes to the file
at once). `stride` picks every hundredth point of a row; a box that goes beyond the field is refused by name.

The program: `docs/examples/src/c_slabs.F90`.
