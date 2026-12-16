---
title: List what a file holds
---

# List what a file holds

`names` lists a group and `kind_of` tells what each name is. A procedure that calls itself does the rest:

<<< @/examples/snippets/list_file-list.F90{fortran}

<<< @/examples/output/list_file.txt{text}

The file opens once; `file` is a variable of the program that contains the procedure. If links of the file form a loop the procedure never
ends: add a limit to the depth when you cannot trust the file.

The program: `docs/examples/src/list_file.F90`.
