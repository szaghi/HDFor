---
title: Tables
---

# 7. Tables

Four sensors on the plate, each with a number, a place, a position and a reading: a row each, one member per column. A
table is made column by column, from the arrays the program already has, and written as one compound dataset:

<<< @/examples/snippets/t07_tables-write.F90{fortran}

An array a row, such as the two coordinates of a position, is a rank-2 array: its first dimension is the member, its second
the rows. Texts keep the length of their variable.

Read back, a table is read one member at a time; `members` lists them:

<<< @/examples/snippets/t07_tables-read.F90{fortran}

<<< @/examples/output/t07.txt{text}

For Python it is a structured array, `h5py.File('sensors.h5')['sensors'][:]`, its fields `id`, `place`, `xy`, `reading`.
A member of a compound written by NumPy or PyTables is read the same way, a member in a member by its path, `pos/x`
([Reading a file](/guide/reading-kinds#tables)).

The whole program: `docs/examples/src/t07_tables.F90`.
