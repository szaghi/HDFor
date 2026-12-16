---
title: Compression
---

# 5. Compression

One argument more, from 1 (fastest) to 9 (smallest):

<<< @/examples/snippets/t05_compression-write.F90{fortran}

<<< @/examples/output/t05.txt{text}

The field is as smooth as they come, and in double precision it still takes 63 % of its size: the last digits of a computed number look
random, and random digits do not compress. Integers that repeat nearly vanish.

Compressing is slow, from twenty to a hundred times slower than writing. [Compression](/guide/compression) has the speeds, and says
when it pays: for files to keep and to move, not for checkpoints.

The whole program: `docs/examples/src/t05_compression.F90`.
