---
title: Groups and attributes
---

# 3. Groups and attributes

The plate changes in time. Each instant gets a group, and what is not a field (the time, the unit, a title) becomes an attribute:

<<< @/examples/snippets/t03_groups-write.F90{fortran}

Nobody creates the groups: the path of the first dataset makes them. An attribute needs its object to be there already, so
it comes after it.

Reading starts from the names, which come sorted. Hence the zeros in `step_0001`: without them `step_10` would come before `step_2`.

<<< @/examples/snippets/t03_groups-read.F90{fortran}

<<< @/examples/output/t03.txt{text}

The whole program: `docs/examples/src/t03_groups.F90`.
