---
title: Reading it back
---

# 2. Reading it back

Another program has the name of the file and that of the dataset, not its size. It can ask:

<<< @/examples/snippets/t02_read_back-ask.F90{fortran}

or let HDFor allocate the variable:

<<< @/examples/snippets/t02_read_back-read.F90{fortran}

<<< @/examples/output/t02.txt{text}

Narrowing is never silent: a variable in single precision is an error here, unless the read asks for it with `convert=.true.`; a wider kind is fine. With a variable that already has its shape,
`read` takes the place of `read_allocatable`, and the shape must be that of the dataset.

The whole program: `docs/examples/src/t02_read_back.F90`.
