---
title: Tutorial
---

# Tutorial

Seven short chapters around one subject, a plate heated on one side: from its first file to a program that survives a damaged one.
Each chapter is a complete program of `docs/examples/src`; the code and the output on these pages are taken from it
by `scripts/docs_examples.sh`, and CI fails when they differ.

| Chapter | You learn |
|---|---|
| [1. A first file](./01-first-file) | `create`, `write`, `close` |
| [2. Reading it back](./02-read-back) | `open`, asking for the kind and the dimensions, `read_allocatable` |
| [3. Groups and attributes](./03-groups) | a group for each instant, times and units beside the data |
| [4. A run that does not end](./04-long-run) | `flush`, and what is left when the job is killed |
| [5. Compression](./05-compression) | how much it saves, on which data |
| [6. Input you cannot trust](./06-robust-input) | the error argument and its codes |
| [7. Tables](./07-tables) | a table from one array per column, read back by member |

To build one, with the library made by `fobis build --mode static-gnu`:

```bash
L=lib/gnu/static
gfortran -I$L/mod docs/examples/src/t01_first_file.F90 $L/libhdfor.a -o t01_first_file
./t01_first_file
```
