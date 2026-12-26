---
title: Decisions
---

# Decisions

The choices that shaped HDFor, each with its options, the recommendation and the outcome, as the owner decided them in the
plan of the official API ([szaghi/HDFor#4](https://github.com/szaghi/HDFor/issues/4), whose table keeps one line for each
and a link here). They are kept as they were written: later steps are told where they changed a decision.

## D1: The shape of the API: verbs on paths, plus handles

The shape of the API. Options: **A** verbs on paths only, every new feature an optional argument of `read` and
`write`; **B** the verbs on paths stay as the short form, and a dataset handle (`hdf5_dataset`, from
`file%dataset(path)`) carries what has a state: appending, writing by parts, collective transfers; **C** the
official model (identifiers for files, groups, spaces, types, property lists). Recommended: **B**: one call for one
array, as today, and no repeated lookups in a loop of a million slabs; no identifier the user must close (a final
procedure does it), no property list (keyword arguments with defaults). Outcome: **B**; owner, 2026-12-17.

As built: a handle is a value, with nothing to free; no final procedure was needed.

## D2: Changing a file that exists

Changing a file that exists. Options: **A** open read-write and *add*: new objects and attributes, datasets
grown, attributes replaced; new metadata go at the end, the superblock last, so a killed run leaves the file as it
was at the last `flush`; freed space is not reused (phase 6); **B** full change at once, deletion and free-space
reuse included; **C** keep "written once", VTKFortran keeps its bindings. Recommended: **A** now, the rest in 5.1:
it is all VTKFortran does, and it keeps the safety HDFor has today. Outcome: **A**; owner, 2026-12-17.

As built, one exception (2026-12-23): a dimension scale, or a dataset with scales, that changes keeps its address, its
first block written again in place, so that the references of the other datasets stay right ([Changing a
file](./changing#changing-a-file)).

## D3: The parallel model

The parallel model. Options: **A** both: datasets owned by one rank, and datasets shared by all, each rank
its part; metadata calls collective (every rank, same arguments, as parallel HDF5 asks), metadata written by rank 0,
data by collective MPI-IO; **B** datasets owned by one rank only (MOTIOn 5.2 as written). Recommended: **A**,
in two times: rank-owned datasets in phase 1 (MOTIOn), shared ones in phase 2 (VTKFortran, and ADAM's restarts at
scale after). Outcome: **A**, staged as recommended; and the data are **declared collectively**: every dataset,
owned or shared, is created by all ranks with the same arguments (its owner named), so its place in the file is known
at creation and its data are written at once, no copy held. Not chosen: data held by their rank until `flush`
(deadlock-free, but a copy of what a rank wrote). Owner, 2026-12-16. Consequences: MOTIOn declares the blocks of
all ranks before its first field (1.3); compressed chunks, whose sizes are not known at creation, wait compressed at
their owner until `flush` or `close` (1.2).

## D4: MPI in the build

MPI in the build. Options: **A** module `hdfor_mpi` compiled only with `-DHDFOR_MPI` (FoBiS modes
`*-mpi-*`); `mpi_f08`; fpm builds the serial library only; **B** MPI always. Recommended: **A**: the default build
stays a Fortran compiler and nothing else. Outcome: **A**, with the communicator a default `integer` in the API, as
MOTIOn (`use mpi`) and VTKFortran pass it; `mpi_f08` inside. LFortran is left out of the MPI modes and gates. Owner,
2026-12-16.

## D5: Reading in another kind

Reading in another kind. Options: **A** like the HDF5 library: any number into any number kind, an error
only on overflow; **B** widening silently (4-byte real into `R8P`, 2-byte integer into `I4P`), narrowing only with
`convert=.true.`, overflow an error either way. Recommended: **B**: HDFor never changes a value behind the caller's
back, and the common case costs nothing. Outcome: **B**; owner, 2026-12-17.

## D6: Kinds that Fortran has not

Kinds that Fortran has not. Unsigned integers: **A** read into the next wider signed kind, 8-byte
unsigned only when every value fits; **B** same width, the bits as they are. Reals of 2 bytes: into `R4P`. Reals of
16 bytes: `R16P` where the compiler has it, a compile-time flag elsewhere. Recommended: **A**, with **B** on request
(`bits=.true.`). Outcome: **A**: an unsigned integer is read into the next wider signed kind, and an 8-byte unsigned
value above `huge(I8P)` is refused with an error; owner, 2026-12-18.

## D7: Compound types in Fortran

Compound types in Fortran. Options: **A** by member: `read(path, x, member='x')`, a table written from one
array per member; **B** a derived type mapped by a member list the user gives once; **C** both. Recommended: **C**,
**A** first (2.4): Fortran has no reflection, and members by column are what numerical codes use. Outcome:
**C**, **A** first: `member=` on reads, `kind_of` and `dims`, `f%members`, tables written by `hdf5_table` (3.4);
**B** later; owner, 2026-12-18.

## D8: The index of the chunks of a growing dataset

The index of the chunks of a growing dataset, written. Options: **A** layout 3 with a v1 B-tree: every HDF5
version reads it; **B** layout 4 with an extensible array, as the library writes in its newer format. Both are
read (2.3). Recommended: **A**: the widest readership, and HDFor's writer already writes v1 B-trees. Outcome:
**A**; owner, 2026-12-17.

## D9: Where the parallel plan lives

Where the parallel plan lives. Options: **A** here: the library's half of szaghi/MOTIOn#6 step 5.2 moves to
1.1 to 1.3, and 5.2 there keeps `open_file(..., shared=.true.)` and the XDMF; **B** as now, in MOTIOn.
Recommended: **A**: the code lives here (MOTIOn#6, D12), and VTKFortran and foresight need it without MOTIOn.
Outcome: **A**, HDFor is the truth for its own life; szaghi/MOTIOn#6 step 5.2 amended to point here; owner,
2026-12-16.

## D10: Versions and the stability of the API

Versions. Options: **A** 0.2.0 at G1, 0.3.0 at G2, 0.4.0 at G3, 1.0.0 at G4 with the API frozen (additions only
after it); **B** 1.0.0 at G2. Recommended: **A**: phase 3 may still change signatures that phase 2 introduces. Outcome: **A**; owner,
2026-12-16. As released: 0.2.0 at G1, a minor release for steps of phase 2 (0.3.0 to 0.7.0), 0.8.0 at G2 and G3
together; 1.0.0 at G4 stands.

## D11: 5.7's gate: what "rank 0 is no bottleneck" means

5.7's gate (from the profile of 2026-12-21, [report](https://github.com/szaghi/HDFor/issues/4#issuecomment-7905750779)).
With all datasets in one group (MOTIOn's layout, the bench's), that group's index of links is built on one rank in
time proportional to the datasets, whatever else is parallel: "256 ranks under 8 times 32 ranks" sits at that floor.
Options: **A** the ranks no slower than one rank: at 256 ranks and 102,400 datasets, the time is at most that of one
rank writing the same 102,400 datasets (today `close` 0.588 s against 0.230 s with `size_at_close=.false.`); the
ratio of 256 to 32 reported, not gating; **B** keep 8 times, `size_at_close=.false.` on Lustre; **C** 8 times on a
layout of a group per rank. Recommended: **A**: it says what the step wants, and it can fail. Outcome: **A**; owner,
2026-12-21.

## D12: 5.7's scope: close only, or declare and close

5.7's scope. `declare` grows more than `close` (0.069 to 1.21 s from 32 to 256 ranks): every rank keeps the
full record of every dataset. Options: **A** the gate covers `declare` and `close`, the same criterion for both;
**B** `close` only, `declare` in a later step. Recommended: **A**. Outcome: **A**; owner, 2026-12-21.

## D13: The bytes of a file of several ranks, once headers are encoded in parts

The bytes of a file of several ranks, once the owners encode their headers. Options: **A** the same bytes as
today: rank 0 still orders the headers and gives their addresses, each rank writes its own in one collective write;
**B** each rank's headers together, after a prefix sum: fewer writes, new bytes for files of several ranks.
Recommended: **A**: the regression check stays byte for byte (the MPI tests' files, MOTIOn's 1,875 files).
Outcome: **A**; owner, 2026-12-21.

## D14: The size set before closing, by file system

`size_at_close`, needed on NFS (#5), only a cost on Lustre and local disks (an `ftruncate` on every rank, 0.52 s
at 256 ranks). Options: **A** the option as it is, `.true.` by default, the guide advising `.false.` on Lustre and local
disks; **B** an automatic default from `/proc/self/mountinfo` (Linux only). Recommended: **A**: portable, no guess.
Outcome: **A**; owner, 2026-12-21.

## D15: 5.7 part 2: what a rank keeps of the datasets of the others

5.7 part 2, from the night of 2026-12-21 ([report](https://github.com/szaghi/HDFor/issues/4#issuecomment-7910152786)):
part 1 is even at 256 ranks; the gap to D11 is the records every rank frees (`writer_node` 1,064 bytes). Options: **A**
light records, `f%dims`, `f%kind_of` and reads of a file being written refused for the datasets of other ranks (VTKFortran
calls the first two while it writes); **B** complete records that weigh less, the parts an object does not use held apart
in arrays of the file (no allocatable scalar components: nvfortran 26.9 crashes freeing them), no change of behaviour;
**C** D11 relaxed. Recommended: **B** first. Outcome: **B**; owner, 2026-12-21.

## D16: 5.7 closed on what part 2 gives

5.7 after part 2 B ([report](https://github.com/szaghi/HDFor/issues/4#issuecomment-7925749448)): at 256 ranks and
102,400 datasets `declare` 0.986 s and `close` 0.496 s (-24 % and -17 %), 2.13 and 2.40 times one rank: D11's gate not
met, and out of B's reach (every rank keeps, frees and declares a record of every dataset). Options: **A** light records
(API change: `f%dims`, `f%kind_of` refused for the datasets of other ranks); **B** more parts held apart (about 10 to 15 %
more); **C** D11 relaxed to what B gives, 5.7 closed on this measure. Outcome: **C**; owner, 2026-12-21. D11's gate is
replaced in 5.7 by the measured bound; light records (A) stay possible later, if a consumer needs more ranks.

## D17: 5.5: how a non-blocking write is started and completed

5.5's API. Options: **A** `call f%write(path, x, error, nonblocking=.true.)` returns at once, `call f%wait(error)`
completes every write pending in the file (and `flush` and `close` do); **B** through dataset handles, a wait per dataset.
Recommended: **A**: one optional argument and one method, the calls of today unchanged. Outcome: **A**; owner, 2026-12-21.

## D18: 5.5: who keeps the array of a non-blocking write

The array of a non-blocking write is read after the call returns. Options: **A** HDFor copies it at the call (the
caller may change or free it at once; memory as much as the bytes pending); **B** the caller keeps it unchanged until the
wait, declared `asynchronous` (no copy; a mistake corrupts the file without an error). Recommended: **A**. Outcome: **A**;
owner, 2026-12-21. Amended 2026-12-22, after A failed 5.5's gate by the cost of the copy (Lustre 1.32-1.60x,
[report](https://github.com/szaghi/HDFor/issues/4#issuecomment-7937986415)): **B** by default, **A** with
`copy=.true.`; a strided section, a big-endian host and nvfortran 26.9 (szaghi/HDFor#3, B15, B16) are always copied
([report](https://github.com/szaghi/HDFor/issues/4#issuecomment-7941077301)).

## D19: 5.6: what data on the GPU means

5.6 as first written (device arrays written without a host copy, staged by chunk) serves no consumer: ADAM's two
GPU backends (`nvf`, `fnl`; ADAM cc795a01) keep the whole field on the host for the AMR (`field%q`, filled by
`copy_gpu_cpu`), and transpose it on the device into the file's layout before copying it (`adam_field_nvf_object.F90`
`copy_transpose_gpu_cpu`). What a GPU code loses at a checkpoint is time: the copy to the host is small against the write
(estimate, not measured: 4 GB per GPU, about 0.2 s over PCIe 4 against 4-8 s to the file system), and the GPU waits for
the write. Options: **A** drop 5.6, 5.5 covers it; **B** 5.6 is a GPU code's checkpoint overlapped with its kernels:
copy a block to the host, start its non-blocking write (5.5), the kernels go on, wait before the next copy; an example,
a test and the guide, no OpenACC in the library; **C** 5.6 as written (`hdfor_device.F90`, OpenACC behind a flag).
Recommended: **B**. Outcome: **B**; owner, 2026-12-22.

## D20: 5.6: device buffers handed to MPI-IO

Device buffers handed to MPI-IO (`!$acc host_data use_device` into `MPI_File_write_at`), saving the copy to the
host. Open MPI's OMPIO stages device buffers through the host itself, so the gain is at most the copy (about 5 % of a
checkpoint, estimated). Options: measure first, adopt only above the noise; or no. Recommended and outcome: **measure
first** (5.6's T-row); owner, 2026-12-22.

## D21: G5: a GPU column

G5 measures a checkpoint on CPU nodes only; ADAM runs on GPUs. Recommended and outcome: a **GPU column** in G5,
the checkpoint overlapped as in 5.6; owner, 2026-12-22.

## D22: 4.1: how the corpus is made and kept

The corpus. Options: **A** written by `scripts/make_corpus.py` in venvs of pinned writers, determinism forced
where the writer allows (h5py `track_times=False`), a committed manifest of writer, version and digest per file, the
files in `build/corpus`; a writer whose bytes differ run to run has its file committed; **B** every file committed;
**C** sample files fetched. Recommended and outcome: **A**; owner, 2026-12-22.

## D23: 4.1: which writers

The writers, by what runs here: h5py on HDF5 1.14 and 2.0, PyTables, VTKHDF (`vtk` wheel), `hdf5plugin` (szip,
zstd, LZF, for 4.3), netCDF4-python for netCDF-4 (the netCDF-C library that netcdf-fortran calls), JLD2 by Julia in
Docker; XDMF codes dropped (their data files are h5py's or the library's). Outcome: as recommended; owner, 2026-12-22.
Order after 4.1: 4.3 and 4.2 first, then 4.4 to 4.6.

## D24: 4.1: the corpus rebuilt in CI

The corpus rebuilt by the Judges workflow at every push (venvs cached), not only locally. Recommended and
outcome: **yes**; owner, 2026-12-22.

## D25: Which objects keep their address when a file changes

From the night of 2026-12-23, which found that an object HDFor changed got a new header elsewhere and every reference to it
kept leading to the old one. Options: **A** every object that changes keeps its address (its first block written again in
place, as the HDF5 library does): references of every kind stay right, but a program killed in the last few writes of a
`flush` or `close` can leave a step half done, where today it never does (`scripts/check_killed_change.sh`); **B** only the
objects known to be pointed to keep it: dimension scales, datasets with scales, scales with a `REFERENCE_LIST` (what netCDF
and h5py's `dims` follow); the other objects move as before, nothing of theirs written over; **C** as B, and the datasets of
references read at the first change, to know what they point to (a walk of the file). Recommended: **B**: what the
ecosystem points to is covered, MOTIOn's restarts keep the guarantee of the kill test, and no consumer of HDFor writes
references of other kinds; **C** if one does. Outcome: **B**; owner, 2026-12-23. What B leaves is told in [Changing a
file](./changing#changing-a-file).
