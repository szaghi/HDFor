---
title: A run that does not end
---

# 4. A run that does not end

A long simulation writes 1,000 steps, and the queue kills it at step 47. What is in the file?

<<< @/examples/snippets/t04_long_run-write.F90{fortran}

<<< @/examples/output/t04.txt{text}

Every step up to the last `flush`:

<<< @/examples/snippets/t04_long_run-look.F90{fortran}

<<< @/examples/output/t04_look.txt{text}

Without `flush` the file would have been refused by every tool: HDFor writes the superblock, the first bytes of an HDF5 file, after
everything else. So a file is whole up to a moment you chose, or is not a file; it is never one with a hole that nobody notices.

A `flush` costs the metadata written so far, some 150 bytes for each dataset, written again each time. One after each time step, or each ten, is a good
rhythm; one after each dataset is not.

The whole program: `docs/examples/src/t04_long_run.F90`.
