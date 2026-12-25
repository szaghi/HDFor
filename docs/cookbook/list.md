---
title: List what a file holds
---

# List what a file holds

::: info Not in version 1.0.0
`visit` and `info` are on the branch `main`, for the next release; with 1.0.0, `names` and `kind_of` list a group ([Reading a file](/guide/reading#open-look-around-close)).
:::

Somebody gives you a file. `visit` lists every object in it, once each, depth first and by name, as h5py's `visititems`
does; `info` tells what each is, how its data are stored and how many bytes they take:

<<< @/examples/snippets/c_walk-walk.F90{fortran}

<<< @/examples/output/walk.txt{text}

`visit` follows hard links only and lists an object reached again by another link once, so it ends on any file, links that
form a loop included. `info` tells also the filters of a compressed dataset (`about%filters`), where the data of one in one
piece start (`about%offset`, for a reader that maps the file), its attributes and hard links, and of an attribute
(`attribute=`) its kind and bytes: [Walking a file](/guide/reading#walking-a-file).

To read what you found, `kind_of` and `dims` give the variable to declare, and `read_allocatable` fills it
([Reading it back](/tutorial/02-read-back)). `names` lists one group and `attribute_names` the attributes of an object, when
the whole tree is more than you need.

The program: `docs/examples/src/c_walk.F90`.
