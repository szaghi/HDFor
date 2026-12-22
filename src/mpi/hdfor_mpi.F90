!< HDFor, one file written by the ranks of an MPI program.
module hdfor_mpi
!< HDFor, one file written by the ranks of an MPI program.
!<
!< `mpi_store` is a byte store over MPI-IO: a file of the system opened by every rank of a communicator. Given to `create`, it
!< makes a file that all the ranks write together:
!<
!<```fortran
!< call f%create('run.h5', error, store=mpi_store(comm))
!< call f%declare('/block_1', 0._R8P, [nx, ny, nz], error, owner=1)   ! every rank, every dataset
!< if (rank == 1) call f%write('/block_1', block, error)              ! the owner, when it likes
!< call f%close(error)                                                ! every rank
!<```
!<
!< Every rank declares every dataset, group and attribute, in the same order and with the same arguments; the ranks then know where
!< each dataset goes, and its owner writes the data there at once, by independent MPI-IO. `create`, `flush` and `close` are
!< collective: there the ranks agree first, so that an error on one rank, or a declaration that differs, is an error on all,
!< and none waits for the others. Rank 0 writes the metadata.
!<
!< For the file system, as the HDF5 library's file access list gives them: `info=` an MPI info object, its hints passed to
!< `MPI_File_open` (`h5pset_fapl_mpio_f`); `align=` bytes, the data of a dataset, or a chunk, of at least `threshold=` bytes (1
!< unless told) start at a multiple of them (`h5pset_alignment_f`), as a stripe of the file system asks:
!<
!<```fortran
!< call f%create('run.h5', error, store=mpi_store(comm, info=info, align=1048576, threshold=65536))
!<```
!<
!< Every rank gives the same. Without them the file is the same, byte for byte.
!<
!< `gather=` bytes: the writes of a rank that follow one another in the file are held, up to that many bytes, and written as
!< one: the blocks of a rank, each of a few datasets, reach the file system in large writes. What is held is written before any
!< read, collective write, `flush` or `close`, so the file is the same, byte for byte; a rank holds `gather` bytes more.
!<
!< `size_at_close=` (true unless told): `close` sets the size of a file written to its end before `MPI_File_close`, as the HDF5
!< library does (`H5FD__mpio_truncate`). On NFS that makes each node send what it holds of the file at once; without it the
!< ranks' closes send it one after the other, twice as long from two nodes on. It costs elsewhere: Open MPI sets the size by
!< an `ftruncate` on every rank, ~0.5 s a close with 64 ranks on a node's own disk (szaghi/HDFor#5). The file is the same, byte
!< for byte, either way; a program that knows its files are on a local disk gives `.false.`.
!<
!< Given to `open`, it makes a file that all the ranks read together, each what it wants, as a restart where every rank reads
!< its own blocks:
!<
!<```fortran
!< call f%open('run.h5', error, store=mpi_store(comm))   ! every rank
!< call f%read('/block_7', block, error)                 ! a rank, its own
!<```
!<
!< There rank 0 alone reads the metadata of the file, once, as `open` walks it all (groups, headers, the indexes of the chunks,
!< attributes); every rank receives them, and reads them from memory after, until `close`: the other ranks read only their
!< data, by independent MPI-IO, and no two ranks read the same metadata from the file system. Every rank holds the metadata of
!< the file, up to 1 GiB (`KEPT_MAX`); what lies past that is read by the ranks that need it.
!<
!< The module is compiled only by the MPI modes of the build (`src/mpi/`); the library needs no MPI without it. The communicator
!< and the info object are `integer`s, as `mpi` and `mpi_f08` give them (`comm%MPI_VAL`).
use hdfor_error, only : hdf5_error, HDF5_ERROR_ARGUMENT, HDF5_ERROR_IO, HDF5_ERROR_OPEN
use hdfor_store, only : byte_store
use mpi_f08
use penf, only : I1P, I2P, I4P, I8P, R4P, R8P
use, intrinsic :: iso_c_binding, only : c_f_pointer, c_ptr
implicit none
private
public :: mpi_store

integer(I8P), parameter :: PIECE = 1073741824_I8P !< Most bytes of one MPI read or write: the counts are default integers.
integer(I8P), parameter :: KEPT_MAX = 1073741824_I8P !< Most bytes of the metadata shared by rank 0 (`share_reads`).
integer(I8P), parameter :: GAP = 4096_I8P !< Runs noted at most so far apart are shared as one.

type :: pending_write
   !< A write started and not yet complete: its bytes stay untouched until `wait`, here (`start_write`) or the caller's
   !< (`start_write_from`).
   integer(I1P), allocatable :: b(:)            !< The bytes, if the store took them.
   integer(I1P), pointer     :: p(:) => null()  !< The caller's bytes, if they are written in place.
   integer(I8P)              :: n = 0_I8P       !< Bytes.
   type(MPI_Request)         :: request         !< Its request.
endtype pending_write

type, extends(byte_store) :: mpi_store
   !< A file written, or read, by every rank of a communicator.
   private
   type(MPI_Comm)            :: comm               !< The ranks.
   type(MPI_File)            :: handle             !< The file.
   type(MPI_Info)            :: info               !< Hints for MPI-IO, from the user; MPI_INFO_NULL if none.
   integer(I8P)              :: align = 0_I8P      !< Data start at a multiple of it, if above 0.
   integer(I8P)              :: threshold = 1_I8P  !< Bytes of the smallest data aligned.
   integer(I8P)              :: gather = 0_I8P     !< Writes that follow one another held up to these bytes, if above 0.
   integer(I1P), allocatable :: held(:)            !< The writes held: one run of the file.
   integer(I8P)              :: held_at = 0_I8P    !< Byte of the file where the run held starts.
   integer(I8P)              :: held_n = 0_I8P     !< Bytes held.
   integer(I4P)              :: me = 0_I4P         !< This rank.
   integer(I4P)              :: size_ = 1_I4P      !< The ranks.
   logical                   :: is_open = .false.  !< The file is open.
   logical                   :: is_written = .false. !< It was opened to be written: its size is set before it is closed.
   logical                   :: size_at_close = .true. !< The size of a file written is set before it is closed.
   integer(I8P)              :: n = 0_I8P          !< Size of the file: when it was opened, or as far as this rank wrote.
   character(:), allocatable :: filename           !< Name of the file.
   logical                   :: is_noting = .false. !< The runs this rank reads are noted.
   integer(I8P), allocatable :: noted(:,:)         !< The runs noted: byte of the file, bytes.
   integer(I8P)              :: noted_n = 0_I8P    !< Runs noted.
   integer(I8P)              :: kept_runs = 0_I8P  !< Runs of the file kept in memory, shared by rank 0.
   integer(I8P), allocatable :: kept_at(:)         !< Byte of the file where each starts, in increasing order.
   integer(I8P), allocatable :: kept_n(:)          !< Bytes of each.
   integer(I8P), allocatable :: kept_from(:)       !< Bytes of `kept` before each.
   integer(I1P), allocatable :: kept(:)            !< Their bytes, one after the other.
   type(pending_write), allocatable :: pending(:)  !< The writes started, not yet complete.
   integer(I4P)              :: pending_n = 0_I4P  !< Their number.
   contains
      procedure, pass(self) :: close     => mpi_close     !< Close the file, every rank.
      procedure, pass(self) :: flush     => mpi_flush     !< Hand every byte written to the file system, every rank.
      procedure, pass(self) :: flush_at_close => mpi_flush_at_close !< No sync: `close` follows, as in HDF5's MPI-IO driver.
      procedure, pass(self) :: publish   => mpi_publish   !< No sync: MPI-IO's writes are in the system's hands already.
      procedure, pass(self) :: create    => mpi_create    !< Create an empty file, replacing an old one, every rank.
      procedure, pass(self) :: open      => mpi_open      !< Open a file that exists, to read it, every rank.
      procedure, pass(self) :: change    => mpi_change    !< Open a file that exists, to read and change it, every rank.
      procedure, pass(self) :: bytes     => mpi_bytes     !< Return the size of the file, bytes.
      procedure, pass(self) :: rank      => mpi_rank      !< Return the rank of this process, from 0.
      procedure, pass(self) :: ranks     => mpi_ranks     !< Return the ranks that write the file.
      procedure, pass(self) :: agree     => mpi_agree     !< Fail on every rank if one has failed.
      procedure, pass(self) :: total_I8P => mpi_total_I8P !< Return the sums of numbers over the ranks.
      procedure, pass(self) :: write_runs => mpi_write_runs !< Write runs of bytes, every rank its own, by collective MPI-IO.
      procedure, pass(self) :: start_write => mpi_start_write !< Start a write of bytes it takes (`MPI_File_iwrite_at`).
      procedure, pass(self) :: start_write_from => mpi_start_write_from !< Start a write of the caller's bytes, in place.
      procedure, pass(self) :: wait      => mpi_wait_writes !< Complete the writes started.
      procedure, pass(self) :: place     => mpi_place     !< Return where data go: aligned, if asked.
      procedure, pass(self) :: note_reads  => mpi_note_reads  !< Start, or stop, noting the runs this rank reads.
      procedure, pass(self) :: share_reads => mpi_share_reads !< Give every rank the runs rank 0 noted, read from memory after.
      procedure, pass(self) :: least_I8P => mpi_least_I8P !< Return the least of numbers over the ranks.
      procedure, pass(self) :: broadcast_I8P => mpi_broadcast_I8P !< Give every rank the numbers of rank 0.
      procedure, pass(self) :: exchange  => mpi_exchange  !< Send bytes to each rank, receive those sent to this one.
      procedure, pass(self) :: read_I1P  => mpi_read_I1P  !< Read numbers, kind I1P.
      procedure, pass(self) :: read_I2P  => mpi_read_I2P  !< Read numbers, kind I2P.
      procedure, pass(self) :: read_I4P  => mpi_read_I4P  !< Read numbers, kind I4P.
      procedure, pass(self) :: read_I8P  => mpi_read_I8P  !< Read numbers, kind I8P.
      procedure, pass(self) :: read_R4P  => mpi_read_R4P  !< Read numbers, kind R4P.
      procedure, pass(self) :: read_R8P  => mpi_read_R8P  !< Read numbers, kind R8P.
      procedure, pass(self) :: write_I1P => mpi_write_I1P !< Write numbers, kind I1P.
      procedure, pass(self) :: write_I2P => mpi_write_I2P !< Write numbers, kind I2P.
      procedure, pass(self) :: write_I4P => mpi_write_I4P !< Write numbers, kind I4P.
      procedure, pass(self) :: write_I8P => mpi_write_I8P !< Write numbers, kind I8P.
      procedure, pass(self) :: write_R4P => mpi_write_R4P !< Write numbers, kind R4P.
      procedure, pass(self) :: write_R8P => mpi_write_R8P !< Write numbers, kind R8P.
endtype mpi_store

interface mpi_store
   module procedure new_mpi_store
endinterface mpi_store

contains
   function new_mpi_store(comm, info, align, threshold, gather, size_at_close) result(store)
   !< Return the store of the ranks of a communicator: give it to `create`, on every rank, with the same arguments.
   integer, intent(in)           :: comm      !< The communicator, as `mpi` gives it, or `comm%MPI_VAL` of `mpi_f08`.
   integer, intent(in), optional :: info      !< Hints for MPI-IO: an info object, as `mpi` gives it, or `info%MPI_VAL`.
   integer, intent(in), optional :: align     !< Bytes: data start at a multiple of them.
   integer, intent(in), optional :: threshold !< Bytes of the smallest data aligned (1 by default).
   integer, intent(in), optional :: gather    !< Bytes: writes of a rank that follow one another held up to them, written as one.
   logical, intent(in), optional :: size_at_close !< The size of a file written set before it is closed (true by default).
   type(mpi_store)               :: store     !< The store.
   integer                       :: me        !< This rank.
   integer                       :: size_     !< The ranks.

   store%comm%MPI_VAL = comm
   store%info = MPI_INFO_NULL
   if (present(info)) store%info%MPI_VAL = info
   if (present(align)) store%align = int(align, I8P)
   if (present(threshold)) store%threshold = int(threshold, I8P)
   if (present(gather)) store%gather = max(0_I8P, int(gather, I8P))
   if (present(size_at_close)) store%size_at_close = size_at_close
   call MPI_Comm_rank(store%comm, me)
   call MPI_Comm_size(store%comm, size_)
   store%me = int(me, I4P)
   store%size_ = int(size_, I4P)
   endfunction new_mpi_store

   pure function mpi_rank(self) result(rank)
   !< Return the rank of this process, from 0.
   class(mpi_store), intent(in) :: self !< The store.
   integer(I4P)                 :: rank !< Its rank.

   rank = self%me
   endfunction mpi_rank

   pure function mpi_ranks(self) result(ranks)
   !< Return the ranks that write the file.
   class(mpi_store), intent(in) :: self  !< The store.
   integer(I4P)                 :: ranks !< The ranks.

   ranks = self%size_
   endfunction mpi_ranks

   subroutine mpi_agree(self, failed, error)
   !< Fail on every rank if one has failed; `error` keeps the error of a rank that has its own. Every rank calls it.
   class(mpi_store), intent(inout) :: self   !< The store.
   logical,          intent(in)    :: failed !< This rank has failed.
   type(hdf5_error), intent(inout) :: error  !< The error.
   logical                         :: any_   !< A rank has failed.

   call MPI_Allreduce(failed, any_, 1, MPI_LOGICAL, MPI_LOR, self%comm)
   if (any_ .and. .not.error%failed()) then
      if (failed) then
         call error%set(HDF5_ERROR_IO, 'a write has failed: the file is not finished')
      else
         call error%set(HDF5_ERROR_IO, 'another rank has failed: the file is not finished')
      endif
   endif
   endsubroutine mpi_agree

   function mpi_total_I8P(self, x) result(total)
   !< Return the sums of numbers over the ranks: each rank gives its own, zeros where it has none. Every rank calls it.
   class(mpi_store), intent(inout) :: self           !< The store.
   integer(I8P),     intent(in)    :: x(:)           !< The numbers of this rank.
   integer(I8P)                    :: total(size(x)) !< Their sums.

   call MPI_Allreduce(x, total, size(x), MPI_INTEGER8, MPI_SUM, self%comm)
   endfunction mpi_total_I8P

   function mpi_least_I8P(self, x) result(least)
   !< Return the least of numbers over the ranks, each its own. Every rank calls it.
   class(mpi_store), intent(inout) :: self           !< The store.
   integer(I8P),     intent(in)    :: x(:)           !< The numbers of this rank.
   integer(I8P)                    :: least(size(x)) !< The least of each.

   call MPI_Allreduce(x, least, size(x), MPI_INTEGER8, MPI_MIN, self%comm)
   endfunction mpi_least_I8P

   subroutine mpi_broadcast_I8P(self, x)
   !< Give every rank the numbers of rank 0, in place (`MPI_Bcast`). Every rank calls it, with as many numbers.
   class(mpi_store), intent(inout) :: self   !< The store.
   integer(I8P),     intent(inout) :: x(:)   !< The numbers: rank 0's, given; the others', received.
   integer                         :: ierror !< Status of an MPI call.

   call MPI_Bcast(x, size(x), MPI_INTEGER8, 0, self%comm, ierror)
   endsubroutine mpi_broadcast_I8P

   subroutine mpi_exchange(self, counts, bytes, received, error)
   !< Send to each rank its bytes, and receive those every rank sends to this one (`MPI_Alltoallv`): `bytes` holds those of rank
   !< 0, then of rank 1, and so on, `counts(r)` of rank r; `received` those of rank 0, of rank 1, ... Every rank calls it. What a
   !< rank sends, and what it receives, must stay below 2**31 bytes (the counts of MPI are default integers): else nothing is
   !< sent, and every rank has the error.
   class(mpi_store),          intent(inout) :: self        !< The store.
   integer(I8P),              intent(in)    :: counts(0:)  !< Bytes for each rank, from 0.
   integer(I1P),              intent(in)    :: bytes(:)    !< The bytes, for rank 0 first.
   integer(I1P), allocatable, intent(out)   :: received(:) !< The bytes received, from rank 0 first.
   type(hdf5_error),          intent(inout) :: error       !< The error.
   integer(I8P)                    :: incoming(0:self%size_-1) !< Bytes from each rank.
   integer                         :: sent(0:self%size_-1)     !< Bytes to each rank, default integers.
   integer                         :: got(0:self%size_-1)      !< Bytes from each rank, default integers.
   integer                         :: sent_at(0:self%size_-1)  !< Where those to each rank start.
   integer                         :: got_at(0:self%size_-1)   !< Where those from each rank start.
   integer                         :: too_many !< 1 if a rank sends or receives too many bytes; then over the ranks.
   integer                         :: ierror   !< Status of an MPI call.
   integer                         :: r        !< Counter.

   call MPI_Alltoall(counts, 1, MPI_INTEGER8, incoming, 1, MPI_INTEGER8, self%comm, ierror)
   too_many = 0
   if (sum(counts) >= 2147483647_I8P .or. sum(incoming) >= 2147483647_I8P .or. size(counts) /= self%size_) too_many = 1
   call MPI_Allreduce(MPI_IN_PLACE, too_many, 1, MPI_INTEGER, MPI_MAX, self%comm, ierror)
   if (too_many > 0) then
      if (.not.error%failed()) call error%set(HDF5_ERROR_IO, 'cannot gather the chunks of '//self%filename// &
                                              ': a rank sends or receives 2**31 bytes or more')
      allocate(received(0))
      return
   endif
   sent = int(counts)
   got = int(incoming)
   sent_at(0) = 0
   got_at(0) = 0
   do r = 1, self%size_ - 1
      sent_at(r) = sent_at(r-1) + sent(r-1)
      got_at(r) = got_at(r-1) + got(r-1)
   enddo
   allocate(received(sum(incoming)))
   call MPI_Alltoallv(bytes, sent, sent_at, MPI_BYTE, received, got, got_at, MPI_BYTE, self%comm, ierror)
   if (ierror /= MPI_SUCCESS .and. .not.error%failed()) call error%set(HDF5_ERROR_IO, 'cannot gather the chunks of '// &
                                                                      self%filename)
   endsubroutine mpi_exchange

   subroutine mpi_create(self, filename, error)
   !< Create an empty file, replacing an old one. Every rank calls it.
   class(mpi_store), intent(inout) :: self     !< The store.
   character(*),     intent(in)    :: filename !< Name of the file.
   type(hdf5_error), intent(inout) :: error    !< The error.
   integer                         :: ierror   !< Status of an MPI call.
   integer                         :: worst    !< The worst status over the ranks.

   if (.not.agreed(self)) then
      call error%set(HDF5_ERROR_ARGUMENT, 'cannot create '//trim(filename)//': align and threshold must be 0 or more, '// &
                     'and they and size_at_close the same on every rank')
      return
   endif
   if (self%me == 0_I4P) call MPI_File_delete(filename, MPI_INFO_NULL, ierror) ! an old file goes, if there is one
   call MPI_Barrier(self%comm)
   call MPI_File_open(self%comm, filename, ior(MPI_MODE_CREATE, MPI_MODE_RDWR), self%info, self%handle, ierror) ! read too: a
   ! file being written is read through its image
   call MPI_Allreduce(ierror, worst, 1, MPI_INTEGER, MPI_MAX, self%comm)
   if (worst /= MPI_SUCCESS) then
      call error%set(HDF5_ERROR_OPEN, 'cannot create '//trim(filename))
      return
   endif
   call forget_kept(self)
   self%is_open = .true.
   self%filename = filename
   self%writer = 0_I4P
   self%n = 0_I8P
   self%held_n = 0_I8P
   self%is_written = .true.
   endsubroutine mpi_create

   subroutine mpi_change(self, filename, error)
   !< Open a file that exists, to read it and to write in it, every rank: what is written goes after what is there, but for the
   !< superblock. Every rank calls it.
   class(mpi_store), intent(inout) :: self     !< The store.
   character(*),     intent(in)    :: filename !< Name of the file.
   type(hdf5_error), intent(inout) :: error    !< The error.
   integer                         :: ierror   !< Status of an MPI call.
   integer                         :: worst    !< The worst status over the ranks.
   integer(MPI_OFFSET_KIND)        :: size_    !< Size of the file, as MPI gives it.

   if (.not.agreed(self)) then
      call error%set(HDF5_ERROR_ARGUMENT, 'cannot open '//trim(filename)//': align and threshold must be 0 or more, '// &
                     'and they and size_at_close the same on every rank')
      return
   endif
   call MPI_File_open(self%comm, filename, MPI_MODE_RDWR, self%info, self%handle, ierror)
   call MPI_Allreduce(ierror, worst, 1, MPI_INTEGER, MPI_MAX, self%comm)
   if (worst /= MPI_SUCCESS) then
      call error%set(HDF5_ERROR_OPEN, 'cannot open '//trim(filename)//' to change it')
      return
   endif
   call forget_kept(self)
   self%is_open = .true.
   self%filename = filename
   self%writer = 0_I4P
   call MPI_File_get_size(self%handle, size_, ierror)
   self%n = int(size_, I8P)
   self%held_n = 0_I8P
   self%is_written = .true.
   endsubroutine mpi_change

   subroutine mpi_open(self, filename, error)
   !< Open a file that exists, to read it. Every rank calls it.
   class(mpi_store), intent(inout) :: self     !< The store.
   character(*),     intent(in)    :: filename !< Name of the file.
   type(hdf5_error), intent(inout) :: error    !< The error.
   integer                         :: ierror   !< Status of an MPI call.
   integer                         :: worst    !< The worst status over the ranks.

   integer(MPI_OFFSET_KIND)        :: size_   !< Size of the file, as MPI gives it.

   call MPI_File_open(self%comm, filename, MPI_MODE_RDONLY, self%info, self%handle, ierror)
   call MPI_Allreduce(ierror, worst, 1, MPI_INTEGER, MPI_MAX, self%comm)
   if (worst /= MPI_SUCCESS) then
      call error%set(HDF5_ERROR_OPEN, 'cannot open '//trim(filename))
      return
   endif
   call forget_kept(self)
   self%is_open = .true.
   self%filename = filename
   call MPI_File_get_size(self%handle, size_, ierror)
   self%n = int(size_, I8P)
   endsubroutine mpi_open

   subroutine mpi_close(self, error)
   !< Close the file. Every rank calls it.
   class(mpi_store), intent(inout) :: self   !< The store.
   type(hdf5_error), intent(inout) :: error  !< The error.
   integer                         :: ierror !< Status of an MPI call.
   integer(I8P)                    :: last   !< The end of the file, over the ranks.

   if (.not.self%is_open) return
   call self%wait(error) ! no write is left pending when the file is closed
   call put_out(self, error)
   if (self%is_written .and. self%size_at_close) then
      ! the size set to the end, as the library does before it closes (H5FD__mpio_truncate): on NFS a change of size makes
      ! each node send what it holds of the file, the nodes at once; a close alone sends it rank by rank, twice as long and
      ! more from two nodes on (szaghi/HDFor#5). The size is that of the file: nothing is cut.
      call MPI_Allreduce(self%n, last, 1, MPI_INTEGER8, MPI_MAX, self%comm)
      call MPI_File_set_size(self%handle, int(last, MPI_OFFSET_KIND), ierror)
      if (ierror /= MPI_SUCCESS .and. .not.error%failed()) call error%set(HDF5_ERROR_IO, 'cannot close '//self%filename)
   endif
   self%is_written = .false.
   call forget_kept(self)
   call MPI_File_close(self%handle, ierror)
   self%is_open = .false.
   if (ierror /= MPI_SUCCESS .and. .not.error%failed()) call error%set(HDF5_ERROR_IO, 'cannot close '//self%filename)
   endsubroutine mpi_close

   subroutine mpi_flush(self, error)
   !< Hand every byte written to the file system. Every rank calls it.
   class(mpi_store), intent(inout) :: self   !< The store.
   type(hdf5_error), intent(inout) :: error  !< The error.
   integer                         :: ierror !< Status of an MPI call.

   if (.not.self%is_open) return
   call self%wait(error) ! the writes started complete before the sync
   call put_out(self, error)
   call MPI_File_sync(self%handle, ierror)
   if (ierror /= MPI_SUCCESS .and. .not.error%failed()) call error%set(HDF5_ERROR_IO, 'cannot write '//self%filename)
   endsubroutine mpi_flush

   subroutine mpi_flush_at_close(self, error)
   !< Check the file is open, and do not sync it: `MPI_File_close` follows, and HDF5's MPI-IO driver does not sync then either
   !< (`H5FD__mpio_flush`: "only sync the file if we are not going to immediately close it"). A sync there costs as much as
   !< writing the file again.
   class(mpi_store), intent(inout) :: self  !< The store.
   type(hdf5_error), intent(inout) :: error !< The error.

   if (.not.self%is_open .and. .not.error%failed()) call error%set(HDF5_ERROR_IO, 'the file is not open')
   call self%wait(error)
   call put_out(self, error)
   endsubroutine mpi_flush_at_close

   subroutine mpi_publish(self, error)
   !< Check the file is open, and do not sync it: what MPI-IO writes is in the system's hands, readable by other programs, as
   !< soon as the write returns; a sync would only make it durable, and costs as much as writing it again.
   class(mpi_store), intent(inout) :: self  !< The store.
   type(hdf5_error), intent(inout) :: error !< The error.

   if (.not.self%is_open .and. .not.error%failed()) call error%set(HDF5_ERROR_IO, 'the file is not open')
   call self%wait(error)
   call put_out(self, error)
   endsubroutine mpi_publish

   subroutine mpi_write_runs(self, position, length, bytes, error)
   !< Write runs of bytes, every rank its own, by one collective write (`MPI_File_write_all`): the runs are the view of the file of
   !< this rank, an indexed type of bytes. Every rank calls it, one with nothing to write with no run; then the view is the
   !< whole file again. A run, and all the runs of a rank, have fewer than 2**31 bytes.
   !< The bytes between the runs that no rank writes (the padding of the edge chunks of a shared dataset, the elements no rank
   !< wrote) must stay zeros: if the runs leave such gaps and end past the end of the file, the file is first extended to their
   !< end (`MPI_File_set_size`), so that every gap is inside it. Open MPI's data sieving on writes (`fbtl_posix`, under
   !< `fcoll=vulcan`) fills a gap past the end of the file with uninitialised memory, while it reads back one inside the file
   !< (szaghi/HDFor#7, open-mpi/ompi#15039).
   class(mpi_store), intent(inout) :: self        !< The store.
   integer(I8P),     intent(in)    :: position(:) !< Byte of the file where each run goes, from 0, in increasing order.
   integer(I8P),     intent(in)    :: length(:)   !< Bytes of each run.
   integer(I1P),     intent(in)    :: bytes(:)    !< The runs, one after the other.
   type(hdf5_error), intent(inout) :: error       !< The error.
   type(MPI_Datatype)              :: view        !< The runs of this rank, in the file.
   type(MPI_Status)                :: status      !< Status of the write.
   integer, allocatable            :: lengths(:)  !< Bytes of each run, default integers.
   integer(MPI_ADDRESS_KIND), allocatable :: places(:) !< Where each goes.
   integer(I8P)                    :: total       !< Bytes of the runs.
   integer                         :: ierror      !< Status of an MPI call.
   integer(I8P)                    :: failed(2)   !< 1 if this rank cannot write its runs, and its bytes; their sums after.
   integer(I8P)                    :: span(3)     !< The end of the runs of this rank, minus their start, the size of the file it
                                                  !< sees; the largest over the ranks after.
   integer(MPI_OFFSET_KIND)        :: size_       !< Size of the file, as MPI gives it.
   integer                         :: n           !< Runs.

   call self%wait(error) ! the writes started complete before a collective one
   call put_out(self, error) ! the independent writes held go before the collective one
   n = size(position)
   total = sum(length)
   failed = [0_I8P, total]
   if (total >= 2147483647_I8P) failed(1) = 1_I8P ! the count of the write is a default integer
   if (n > 0) then
      if (any(length < 0_I8P) .or. any(position(2:n) < position(1:n-1) + length(1:n-1))) failed(1) = 1_I8P
   endif
   call MPI_Allreduce(MPI_IN_PLACE, failed, 2, MPI_INTEGER8, MPI_SUM, self%comm, ierror)
   if (failed(2) == 0_I8P .and. failed(1) == 0_I8P) return ! no rank has a byte: no write (Open MPI's OMPIO divides by
                                                            ! the bytes of all, a trap with the floating-point checks on)
   if (failed(1) > 0_I8P) then ! no rank writes: the write is collective, and the view of every rank must be sound
      if (.not.error%failed()) call error%set(HDF5_ERROR_IO, 'cannot write the runs of '//self%filename// &
                                              ': a rank has more than 2**31 bytes, or runs that are not in order')
      return
   endif
   call MPI_File_get_size(self%handle, size_, ierror)
   span = [0_I8P, -huge(1_I8P), int(size_, I8P)]
   if (n > 0) span(1:2) = [position(n) + length(n), -position(1)]
   call MPI_Allreduce(MPI_IN_PLACE, span, 3, MPI_INTEGER8, MPI_MAX, self%comm, ierror) ! the same on every rank: set_size
   ! is collective, and the size each rank sees may lag the writes of the others
   if (span(1) > span(3) .and. failed(2) < span(1) + span(2)) then ! gaps, and past the end of the file: inside it
      call MPI_File_set_size(self%handle, int(span(1), MPI_OFFSET_KIND), ierror)
      if (ierror /= MPI_SUCCESS .and. .not.error%failed()) call error%set(HDF5_ERROR_IO, 'cannot write '//self%filename)
      self%n = max(self%n, span(1))
   endif
   allocate(lengths(max(1, n)), places(max(1, n)))
   lengths = 0
   places = 0_MPI_ADDRESS_KIND
   if (n > 0) then
      lengths(1:n) = int(length)
      places(1:n) = int(position, MPI_ADDRESS_KIND)
   endif
   call MPI_Type_create_hindexed(max(1, n), lengths, places, MPI_BYTE, view, ierror)
   call MPI_Type_commit(view, ierror)
   call MPI_File_set_view(self%handle, 0_MPI_OFFSET_KIND, MPI_BYTE, view, 'native', MPI_INFO_NULL, ierror)
   if (ierror == MPI_SUCCESS) call MPI_File_write_all(self%handle, bytes, int(total), MPI_BYTE, status, ierror)
   if (ierror /= MPI_SUCCESS) call error%set(HDF5_ERROR_IO, 'cannot write '//self%filename)
   call MPI_File_set_view(self%handle, 0_MPI_OFFSET_KIND, MPI_BYTE, MPI_BYTE, 'native', MPI_INFO_NULL, ierror)
   call MPI_Type_free(view, ierror)
   if (n > 0) self%n = max(self%n, position(n) + length(n))
   endsubroutine mpi_write_runs

   subroutine put_out(self, error)
   !< Write what is held, by this rank alone.
   class(mpi_store), intent(inout) :: self   !< The store.
   type(hdf5_error), intent(inout) :: error  !< The error.
   type(MPI_Status)                :: status !< Status of the write.
   integer                         :: ierror !< Status of an MPI call.

   if (self%held_n == 0_I8P) return
   call MPI_File_write_at(self%handle, int(self%held_at, MPI_OFFSET_KIND), self%held, int(self%held_n), MPI_BYTE, status, &
                          ierror)
   self%held_n = 0_I8P
   if (ierror /= MPI_SUCCESS .and. .not.error%failed()) call error%set(HDF5_ERROR_IO, 'cannot write '//self%filename)
   endsubroutine put_out

   subroutine mpi_start_write(self, position, bytes, error)
   !< Start a write of bytes by this rank alone (`MPI_File_iwrite_at`), completed by `wait`, `flush` or `close`: the store takes
   !< the bytes (`bytes` is left unallocated) and keeps them untouched until then. If this rank is not the one chosen to write
   !< (`select_writer`), nothing is written. Bytes of 2**31 or more are written at once.
   class(mpi_store),          intent(inout) :: self     !< The store.
   integer(I8P),              intent(in)    :: position !< Byte of the file where they go, from 0.
   integer(I1P), allocatable, intent(inout) :: bytes(:) !< The bytes; left unallocated.
   type(hdf5_error),          intent(inout) :: error    !< The error.
   integer(I8P)                             :: n        !< Bytes.
   integer                                  :: ierror   !< Status of an MPI call.
   integer(I4P)                             :: k        !< The write.

   n = size(bytes, kind=I8P)
   if (self%me /= self%writer .or. n == 0_I8P) then
      deallocate(bytes)
      return
   endif
   if (n >= 2147483647_I8P) then ! the count of MPI is a default integer
      call self%write_I1P(position, bytes, n, error)
      deallocate(bytes)
      return
   endif
   call put_out(self, error) ! what is held goes first
   if (error%failed()) then
      deallocate(bytes)
      return
   endif
   k = next_pending(self)
   call move_alloc(from=bytes, to=self%pending(k)%b)
   self%pending(k)%n = n
   call MPI_File_iwrite_at(self%handle, int(position, MPI_OFFSET_KIND), self%pending(k)%b, int(n), MPI_BYTE, &
                           self%pending(k)%request, ierror)
   if (ierror /= MPI_SUCCESS) then
      deallocate(self%pending(k)%b)
      if (.not.error%failed()) call error%set(HDF5_ERROR_IO, 'cannot write '//self%filename)
      return
   endif
   self%pending_n = k
   self%n = max(self%n, position + n)
   endsubroutine mpi_start_write

   subroutine mpi_start_write_from(self, position, origin, n, error)
   !< Start a write of n bytes by this rank alone (`MPI_File_iwrite_at`), completed by `wait`, `flush` or `close`, read by MPI in
   !< place from `origin`: the caller leaves them as they are, and where they are, until then. If this rank is not the one
   !< chosen to write (`select_writer`), nothing is written. Bytes of 2**31 or more are written at once.
   class(mpi_store), intent(inout) :: self     !< The store.
   integer(I8P),     intent(in)    :: position !< Byte of the file where they go, from 0.
   type(c_ptr),      intent(in)    :: origin   !< Where the bytes are, in memory.
   integer(I8P),     intent(in)    :: n        !< Bytes.
   type(hdf5_error), intent(inout) :: error    !< The error.
   integer(I1P), pointer           :: bytes(:) !< The bytes.
   integer                         :: ierror   !< Status of an MPI call.
   integer(I4P)                    :: k        !< The write.

   if (self%me /= self%writer .or. n <= 0_I8P) return
   call c_f_pointer(origin, bytes, [n])
   if (n >= 2147483647_I8P) then ! the count of MPI is a default integer
      call self%write_I1P(position, bytes, n, error)
      return
   endif
   call put_out(self, error) ! what is held goes first
   if (error%failed()) return
   k = next_pending(self)
   self%pending(k)%p => bytes
   self%pending(k)%n = n
   call MPI_File_iwrite_at(self%handle, int(position, MPI_OFFSET_KIND), self%pending(k)%p, int(n), MPI_BYTE, &
                           self%pending(k)%request, ierror)
   if (ierror /= MPI_SUCCESS) then
      nullify(self%pending(k)%p)
      if (.not.error%failed()) call error%set(HDF5_ERROR_IO, 'cannot write '//self%filename)
      return
   endif
   self%pending_n = k
   self%n = max(self%n, position + n)
   endsubroutine mpi_start_write_from

   function next_pending(self) result(k)
   !< Return the place of the next write started, the room grown if it is full: the bytes are moved, never copied, since MPI
   !< reads them where they are.
   class(mpi_store), intent(inout)  :: self     !< The store.
   integer(I4P)                     :: k        !< The place.
   type(pending_write), allocatable :: grown(:) !< More room.

   if (.not.allocated(self%pending)) allocate(self%pending(8))
   if (self%pending_n == size(self%pending)) then
      allocate(grown(2 * size(self%pending)))
      do k = 1_I4P, self%pending_n
         call move_alloc(from=self%pending(k)%b, to=grown(k)%b)
         grown(k)%p => self%pending(k)%p
         grown(k)%n = self%pending(k)%n
         grown(k)%request = self%pending(k)%request
      enddo
      call move_alloc(from=grown, to=self%pending)
   endif
   k = self%pending_n + 1_I4P
   endfunction next_pending

   subroutine mpi_wait_writes(self, error)
   !< Complete the writes started by this rank (`start_write`, `start_write_from`), and free the bytes the store took. A write
   !< that failed is an error here.
   class(mpi_store), intent(inout) :: self   !< The store.
   type(hdf5_error), intent(inout) :: error  !< The error.
   type(MPI_Status)                :: status !< Status of a write.
   integer                         :: ierror !< Status of an MPI call.
   integer                         :: count_ !< Bytes a write wrote.
   integer(I4P)                    :: k      !< Counter.

   do k = 1_I4P, self%pending_n
      call MPI_Wait(self%pending(k)%request, status, ierror)
      if (ierror == MPI_SUCCESS) call MPI_Get_count(status, MPI_BYTE, count_, ierror)
      if ((ierror /= MPI_SUCCESS .or. int(count_, I8P) /= self%pending(k)%n) .and. .not.error%failed()) &
         call error%set(HDF5_ERROR_IO, 'cannot write '//self%filename)
      if (allocated(self%pending(k)%b)) deallocate(self%pending(k)%b)
      nullify(self%pending(k)%p)
   enddo
   self%pending_n = 0_I4P
   endsubroutine mpi_wait_writes

   subroutine mpi_note_reads(self, is_noting)
   !< Start, or stop, noting the runs of bytes this rank reads, for `share_reads`.
   class(mpi_store), intent(inout) :: self      !< The store.
   logical,          intent(in)    :: is_noting !< Start noting; stop, if false.

   self%is_noting = is_noting
   if (is_noting) self%noted_n = 0_I8P
   endsubroutine mpi_note_reads

   subroutine note(self, position, bytes)
   !< Note a run of bytes read.
   class(mpi_store), intent(inout) :: self     !< The store.
   integer(I8P),     intent(in)    :: position !< Its first byte, from 0.
   integer(I8P),     intent(in)    :: bytes    !< Its bytes.
   integer(I8P), allocatable       :: grown(:,:) !< More room.

   if (bytes <= 0_I8P) return
   if (.not.allocated(self%noted)) allocate(self%noted(2,1024))
   if (self%noted_n == size(self%noted, dim=2, kind=I8P)) then
      allocate(grown(2,2_I8P*self%noted_n))
      grown(:,1:self%noted_n) = self%noted(:,1:self%noted_n)
      call move_alloc(from=grown, to=self%noted)
   endif
   self%noted_n = self%noted_n + 1_I8P
   self%noted(:,self%noted_n) = [position, bytes]
   endsubroutine note

   subroutine mpi_share_reads(self)
   !< Give every rank the runs of bytes rank 0 noted: rank 0 joins those that touch or lie at most `GAP` bytes apart, reads them
   !< (up to `KEPT_MAX` bytes) and broadcasts them; every rank reads them from memory after, until the store is closed. Every
   !< rank calls it. If rank 0 cannot read them, none is shared: each rank reads what it wants.
   class(mpi_store), intent(inout) :: self    !< The store.
   integer(I8P)                    :: head(2) !< Runs, and their bytes.
   integer(I8P)                    :: done    !< Bytes broadcast.
   integer(I8P)                    :: k       !< Counter.
   integer                         :: ierror  !< Status of an MPI call.

   call forget_kept(self)
   head = 0_I8P
   if (self%me == 0_I4P) then
      call join_noted(self)
      call read_kept(self)
      head = [self%kept_runs, 0_I8P]
      if (self%kept_runs > 0_I8P) head(2) = size(self%kept, kind=I8P)
   endif
   self%is_noting = .false.
   self%noted_n = 0_I8P
   if (allocated(self%noted)) deallocate(self%noted)
   if (self%size_ == 1_I4P) return
   call MPI_Bcast(head, 2, MPI_INTEGER8, 0, self%comm, ierror)
   if (head(1) == 0_I8P) then
      call forget_kept(self)
      return
   endif
   if (self%me /= 0_I4P) then
      self%kept_runs = head(1)
      allocate(self%kept_at(head(1)), self%kept_n(head(1)), self%kept_from(head(1)), self%kept(head(2)))
   endif
   call MPI_Bcast(self%kept_at, int(head(1)), MPI_INTEGER8, 0, self%comm, ierror)
   call MPI_Bcast(self%kept_n, int(head(1)), MPI_INTEGER8, 0, self%comm, ierror)
   done = 0_I8P
   do while (done < head(2))
      k = min(PIECE, head(2) - done)
      call MPI_Bcast(self%kept(done+1:done+k), int(k), MPI_BYTE, 0, self%comm, ierror)
      done = done + k
   enddo
   self%kept_from(1) = 0_I8P
   do k = 2_I8P, self%kept_runs
      self%kept_from(k) = self%kept_from(k-1) + self%kept_n(k-1)
   enddo
   endsubroutine mpi_share_reads

   subroutine join_noted(self)
   !< Sort the runs noted, and join those that overlap, touch or lie at most `GAP` bytes apart; keep them up to `KEPT_MAX` bytes,
   !< and inside the file. The result: `kept_at` and `kept_n`, `kept_runs` of them.
   class(mpi_store), intent(inout) :: self  !< The store.
   integer(I8P), allocatable       :: at(:) !< Starts of the runs noted, sorted.
   integer(I8P), allocatable       :: to(:) !< Their ends, past the last byte.
   integer(I8P)                    :: total !< Bytes kept.
   integer(I8P)                    :: last  !< End of the run being joined.
   integer(I8P)                    :: k     !< Counter.

   self%kept_runs = 0_I8P
   if (self%noted_n == 0_I8P) return
   at = self%noted(1,1:self%noted_n)
   to = at + self%noted(2,1:self%noted_n)
   call sort_runs(at, to)
   allocate(self%kept_at(self%noted_n), self%kept_n(self%noted_n))
   total = 0_I8P
   k = 1_I8P
   do while (k <= self%noted_n)
      if (at(k) >= self%n) exit ! past the file: nothing to keep
      last = to(k)
      self%kept_runs = self%kept_runs + 1_I8P
      self%kept_at(self%kept_runs) = at(k)
      k = k + 1_I8P
      do while (k <= self%noted_n)
         if (at(k) > last + GAP) exit
         last = max(last, to(k))
         k = k + 1_I8P
      enddo
      last = min(last, self%n)
      self%kept_n(self%kept_runs) = last - self%kept_at(self%kept_runs)
      if (total + self%kept_n(self%kept_runs) > KEPT_MAX) then ! the rest is read where it is wanted
         self%kept_runs = self%kept_runs - 1_I8P
         exit
      endif
      total = total + self%kept_n(self%kept_runs)
   enddo
   endsubroutine join_noted

   subroutine read_kept(self)
   !< Read the runs to keep, rank 0 alone; none is kept if one cannot be read.
   class(mpi_store), intent(inout) :: self   !< The store.
   type(MPI_Status)                :: status !< Status of a read.
   integer(I8P)                    :: total  !< Bytes of the runs.
   integer(I8P)                    :: done   !< Bytes of a run read.
   integer(I8P)                    :: step   !< Bytes of a read.
   integer(I8P)                    :: k      !< Counter.
   integer                         :: ierror !< Status of an MPI call.

   if (self%kept_runs == 0_I8P) then
      call forget_kept(self)
      return
   endif
   total = sum(self%kept_n(1:self%kept_runs))
   allocate(self%kept_from(self%kept_runs), self%kept(total))
   call shrink(self%kept_at, self%kept_runs)
   call shrink(self%kept_n, self%kept_runs)
   self%kept_from(1) = 0_I8P
   do k = 2_I8P, self%kept_runs
      self%kept_from(k) = self%kept_from(k-1) + self%kept_n(k-1)
   enddo
   do k = 1_I8P, self%kept_runs
      done = 0_I8P
      do while (done < self%kept_n(k))
         step = min(PIECE, self%kept_n(k) - done)
         call MPI_File_read_at(self%handle, int(self%kept_at(k) + done, MPI_OFFSET_KIND), &
                               self%kept(self%kept_from(k)+done+1:self%kept_from(k)+done+step), int(step), MPI_BYTE, status, &
                               ierror)
         if (ierror /= MPI_SUCCESS) then
            call forget_kept(self)
            return
         endif
         done = done + step
      enddo
   enddo
   endsubroutine read_kept

   subroutine sort_runs(at, to)
   !< Sort runs by their start: a heap sort, in place.
   integer(I8P), intent(inout) :: at(:) !< Their starts.
   integer(I8P), intent(inout) :: to(:) !< Their ends.
   integer(I8P)                :: n, k  !< Runs, counter.

   n = size(at, kind=I8P)
   do k = n / 2_I8P, 1_I8P, -1_I8P
      call sift(k, n)
   enddo
   do k = n, 2_I8P, -1_I8P
      call swap(1_I8P, k)
      call sift(1_I8P, k - 1_I8P)
   enddo
   contains
      subroutine sift(first, last)
      !< Sift a run down the heap of the first `last` runs.
      integer(I8P), intent(in) :: first, last !< The run, the end of the heap.
      integer(I8P)             :: i, j        !< Places.

      i = first
      do
         j = 2_I8P * i
         if (j > last) exit
         if (j < last) then
            if (at(j+1) > at(j)) j = j + 1_I8P
         endif
         if (at(i) >= at(j)) exit
         call swap(i, j)
         i = j
      enddo
      endsubroutine sift

      subroutine swap(i, j)
      !< Swap two runs.
      integer(I8P), intent(in) :: i, j !< Their places.
      integer(I8P)             :: t    !< Room.

      t = at(i); at(i) = at(j); at(j) = t
      t = to(i); to(i) = to(j); to(j) = t
      endsubroutine swap
   endsubroutine sort_runs

   pure function kept_run(self, position, bytes) result(k)
   !< Return the run kept that holds bytes of the file, all of them; 0 if none does.
   class(mpi_store), intent(in) :: self     !< The store.
   integer(I8P),     intent(in) :: position !< Their first byte, from 0.
   integer(I8P),     intent(in) :: bytes    !< Their bytes.
   integer(I8P)                 :: k        !< The run.
   integer(I8P)                 :: low, high, middle !< Bounds of the search.

   k = 0_I8P
   if (self%kept_runs == 0_I8P) return
   low = 1_I8P ! the last run that starts at or before the position
   high = self%kept_runs
   if (self%kept_at(1) > position) return
   do while (low < high)
      middle = (low + high + 1_I8P) / 2_I8P
      if (self%kept_at(middle) <= position) then
         low = middle
      else
         high = middle - 1_I8P
      endif
   enddo
   if (position + bytes <= self%kept_at(low) + self%kept_n(low)) k = low
   endfunction kept_run

   subroutine shrink(a, n)
   !< Keep the first n numbers of an array. Not `a = a(1:n)` on the component: nvfortran 26.9 leaves its size (without -acc)
   !< or loses its values (with -acc), and rank 0 then shares no metadata (szaghi/HDFor#3).
   integer(I8P), allocatable, intent(inout) :: a(:) !< The array.
   integer(I8P),              intent(in)    :: n    !< Numbers kept.
   integer(I8P), allocatable                :: b(:) !< Them.

   allocate(b(n))
   b = a(1:n)
   call move_alloc(from=b, to=a)
   endsubroutine shrink

   subroutine forget_kept(self)
   !< Forget the runs kept, and those noted.
   class(mpi_store), intent(inout) :: self !< The store.

   self%kept_runs = 0_I8P
   if (allocated(self%kept_at)) deallocate(self%kept_at)
   if (allocated(self%kept_n)) deallocate(self%kept_n)
   if (allocated(self%kept_from)) deallocate(self%kept_from)
   if (allocated(self%kept)) deallocate(self%kept)
   endsubroutine forget_kept

   pure function mpi_place(self, first, n) result(address)
   !< Return where data of some bytes go, the first free byte of the file given: at the next multiple of `align`, if they have
   !< `threshold` bytes or more (`h5pset_alignment_f`); there, if not.
   class(mpi_store), intent(in) :: self    !< The store.
   integer(I8P),     intent(in) :: first   !< The first free byte, from 0.
   integer(I8P),     intent(in) :: n       !< Bytes of the data.
   integer(I8P)                 :: address !< Where they go.

   address = first
   if (self%align > 1_I8P .and. n >= self%threshold) address = (first + self%align - 1_I8P) / self%align * self%align
   endfunction mpi_place

   function agreed(self)
   !< Return true if the alignment is sound and it and size_at_close are the same on every rank (the size set is collective).
   !< Every rank calls it.
   class(mpi_store), intent(inout) :: self    !< The store.
   logical                         :: agreed  !< They agree.
   integer(I8P)                    :: mine(6) !< This rank's: align, threshold, size_at_close, and their negatives.
   integer(I8P)                    :: most(6) !< The largest over the ranks.

   mine = [self%align, self%threshold, merge(1_I8P, 0_I8P, self%size_at_close), &
           -self%align, -self%threshold, -merge(1_I8P, 0_I8P, self%size_at_close)]
   call MPI_Allreduce(mine, most, 6, MPI_INTEGER8, MPI_MAX, self%comm)
   agreed = most(1) == -most(4) .and. most(2) == -most(5) .and. most(3) == -most(6) .and. self%align >= 0_I8P .and. &
            self%threshold >= 0_I8P
   call MPI_Allreduce(MPI_IN_PLACE, agreed, 1, MPI_LOGICAL, MPI_LAND, self%comm)
   endfunction agreed

   pure function mpi_bytes(self) result(n)
   !< Return the size of the file, bytes: when it was opened, or as far as this rank has written.
   class(mpi_store), intent(in) :: self !< The store.
   integer(I8P)                 :: n    !< Its size.

   n = self%n
   endfunction mpi_bytes

#define VARTYPE integer(I1P)
#define MPI_KIND MPI_INTEGER1
#define STORE_READ mpi_read_I1P
#define STORE_WRITE mpi_write_I1P
#include "hdfor_mpi_values.INC"
#define VARTYPE integer(I2P)
#define MPI_KIND MPI_INTEGER2
#define STORE_READ mpi_read_I2P
#define STORE_WRITE mpi_write_I2P
#include "hdfor_mpi_values.INC"
#define VARTYPE integer(I4P)
#define MPI_KIND MPI_INTEGER4
#define STORE_READ mpi_read_I4P
#define STORE_WRITE mpi_write_I4P
#include "hdfor_mpi_values.INC"
#define VARTYPE integer(I8P)
#define MPI_KIND MPI_INTEGER8
#define STORE_READ mpi_read_I8P
#define STORE_WRITE mpi_write_I8P
#include "hdfor_mpi_values.INC"
#define VARTYPE real(R4P)
#define MPI_KIND MPI_REAL4
#define STORE_READ mpi_read_R4P
#define STORE_WRITE mpi_write_R4P
#include "hdfor_mpi_values.INC"
#define VARTYPE real(R8P)
#define MPI_KIND MPI_REAL8
#define STORE_READ mpi_read_R8P
#define STORE_WRITE mpi_write_R8P
#include "hdfor_mpi_values.INC"
endmodule hdfor_mpi
