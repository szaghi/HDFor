---
title: Input you cannot trust
---

# 6. Input you cannot trust

So far an error stopped the program, with a message. A program that takes its file from a user wants to go on. Every
call has an argument, `error`, right after the ones it needs, which holds a code and a message:

<<< @/examples/snippets/t06_robust_input-read.F90{fortran}

Called on a file that is not there, on a dataset that is not there, on a text file, on a copy of the plate with one byte changed, and on the plate:

<<< @/examples/output/t06.txt{text}

The fourth one is why HDFor writes a checksum with every block of metadata, but the index of a compressed dataset. The data have one only when they are
compressed. The codes are
in [Errors](/guide/errors).

The whole program: `docs/examples/src/t06_robust_input.F90`.
