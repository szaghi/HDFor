---
title: Watch a run while it writes
---

# Watch a run while it writes

::: info Not in version 1.0.0
`swmr=` and `refresh` are on the branch `main`, for the next release ([changelog](/guide/changelog)).
:::

A solver runs for days and writes its residuals, probes or fields into one file; you want to look at them now, from a
monitor of your own, a notebook or a plot, without stopping it. HDF5 calls this *single writer, many readers* (SWMR).

The run creates the file with `swmr=.true.` and flushes when its readers should see what it wrote:

<<< @/examples/snippets/c_swmr-writer.F90{fortran}

A reader opens the file, as any other, while the run has it open:

<<< @/examples/snippets/c_swmr-reader-open.F90{fortran}

and each time it looks, `refresh`es first: it then reads the state of the last flush.

<<< @/examples/snippets/c_swmr-reader-poll.F90{fortran}

<<< @/examples/output/swmr.txt{text}

The program of this page does both in one program, to run as an example; a monitor is another program, as a rule (a program
built by nvfortran cannot open a file it already has open). From Python, h5py follows the same file in its own SWMR mode:

```python
import h5py, time
f = h5py.File('run.h5', 'r', libver='latest', swmr=True)
d = f['residual']
while True:
    d.refresh()
    print(len(d), d[-1] if len(d) else None)
    time.sleep(10)
```

What to know:

- Nothing a flush left is written over, but the first blocks of the objects that change, so a reader never reads a state
  that is not that of a flush. A read that meets a flush halfway fails; `refresh` and read again, as HDF5's own reader
  does.
- Every flush writes the index of the chunks and the headers again after the end of the file: 68 kB a step for one series
  flushed at every step. Flush when someone needs to see, and `compact` the file after the run
  ([Deleting, moving, compacting](/guide/writing#deleting-moving-compacting)).
- The file is whole after every flush: a run killed reads up to its last one ([A run that does not end](/tutorial/04-long-run)).

More: [While another program writes it](/guide/reading#while-another-program-writes-it). The program:
`docs/examples/src/c_swmr.F90`.
