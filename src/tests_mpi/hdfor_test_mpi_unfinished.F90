!< HDFor test: a file of several ranks that cannot be finished fails on every rank, and does not look like a good one.
module hdfor_test_mpi_unfinished_store
!< The store of the ranks on a disk that fills up: on rank 0, which writes the metadata, writes beyond `limit` bytes fail, and so
!< does the write of the superblock when `superblock_fails`. The metadata of a file of several ranks go by one collective write
!< (`write_runs`, every rank the headers of its datasets): rank 0's part of it fails the same way. The settings are of the module: the file keeps its own copy of the
!< store it is given.
use hdfor, only : hdf5_error, HDF5_ERROR_IO
use hdfor_mpi, only : mpi_store
use penf, only : I1P, I4P, I8P, R8P
implicit none
private
public :: full_disk
public :: limit
public :: superblock_fails

integer(I8P) :: limit = huge(1_I8P)        !< Bytes the disk takes.
logical      :: superblock_fails = .false. !< The write at byte 0 fails.

type, extends(mpi_store) :: full_disk
   !< The store of the ranks on a disk that fills up.
   contains
      procedure, pass(self) :: write_I1P => full_write_I1P !< Write bytes, unless the disk is full.
      procedure, pass(self) :: write_R8P => full_write_R8P !< Write reals, unless the disk is full.
      procedure, pass(self) :: write_runs => full_write_runs !< Write runs of all the ranks, unless the disk is full.
endtype full_disk

contains
   subroutine full_write_I1P(self, position, x, n, error)
   !< Write bytes, unless the disk is full: on rank 0 only, as a disk that fills up between two writes.
   class(full_disk), intent(inout) :: self     !< The store.
   integer(I8P),     intent(in)    :: position !< Byte of the first one, from 0.
   integer(I8P),     intent(in)    :: n        !< How many.
   integer(I1P),     intent(in)    :: x(n)     !< The bytes.
   type(hdf5_error), intent(inout) :: error    !< The error.

   if (self%rank() == 0_I4P .and. (position + n > limit .or. (position == 0_I8P .and. superblock_fails))) then
      call error%set(HDF5_ERROR_IO, 'no space left on the device (test)')
      return
   endif
   call self%mpi_store%write_I1P(position, x, n, error)
   endsubroutine full_write_I1P

   subroutine full_write_R8P(self, position, x, n, error)
   !< Write reals, unless the disk is full.
   class(full_disk), intent(inout) :: self     !< The store.
   integer(I8P),     intent(in)    :: position !< Byte of the first one, from 0.
   integer(I8P),     intent(in)    :: n        !< How many.
   real(R8P),        intent(in)    :: x(n)     !< The reals.
   type(hdf5_error), intent(inout) :: error    !< The error.

   if (self%rank() == 0_I4P .and. (position + 8_I8P * n > limit)) then
      call error%set(HDF5_ERROR_IO, 'no space left on the device (test)')
      return
   endif
   call self%mpi_store%write_R8P(position, x, n, error)
   endsubroutine full_write_R8P

   subroutine full_write_runs(self, position, length, bytes, error)
   !< Write runs of all the ranks together, unless the disk is full for rank 0's: then rank 0 still takes part in the collective
   !< write, with no run (the others would wait for it forever), and fails.
   class(full_disk), intent(inout) :: self        !< The store.
   integer(I8P),     intent(in)    :: position(:) !< Byte of the file where each run goes, from 0, in increasing order.
   integer(I8P),     intent(in)    :: length(:)   !< Bytes of each run.
   integer(I1P),     intent(in)    :: bytes(:)    !< The runs, one after the other.
   type(hdf5_error), intent(inout) :: error       !< The error.
   integer(I8P)                    :: none(0)     !< No run.
   integer(I1P)                    :: nothing(1)  !< No byte.
   integer                         :: n           !< Runs.

   n = size(position)
   if (self%rank() == 0_I4P .and. n > 0) then
      if (any(position + length > limit) .or. (position(1) == 0_I8P .and. superblock_fails)) then
         call self%mpi_store%write_runs(none, none, nothing, error)
         if (.not.error%failed()) call error%set(HDF5_ERROR_IO, 'no space left on the device (test)')
         return
      endif
   endif
   call self%mpi_store%write_runs(position, length, bytes, error)
   endsubroutine full_write_runs
endmodule hdfor_test_mpi_unfinished_store

program hdfor_test_mpi_unfinished
!< HDFor test: a file of several ranks that cannot be finished fails on every rank, and does not look like a good one.
!<
!< The disk fills up on rank 0 while it writes the metadata, at `close` and at `flush`; the superblock cannot be written; the last
!< rank alone gives the file up (`abandon`). Each time every rank gets an error, none waits for the others forever, and the file
!< does not have the HDF5 signature. Then text in a file of several ranks: declared, it is written by its owner; not declared, it
!< is refused.
use hdfor
use hdfor_mpi, only : mpi_store
use hdfor_test_mpi_unfinished_store, only : full_disk, limit, superblock_fails
use, intrinsic :: ieee_exceptions, only : ieee_get_halting_mode, ieee_set_halting_mode, ieee_usual
use mpi_f08
use penf, only : I4P, I8P, R8P
implicit none
integer      :: me           !< This rank.
integer      :: ranks        !< The ranks.
integer(I4P) :: checks = 0   !< Checks done.
integer(I4P) :: failures = 0 !< Checks failed.
integer(I4P) :: all_failures !< Checks failed, on every rank.
logical      :: halting(3)   !< The floating-point exceptions that stop the program (debug modes).

call ieee_get_halting_mode(ieee_usual, halting) ! the MPI library may divide by zero while it starts (hwloc)
call ieee_set_halting_mode(ieee_usual, .false.)
call MPI_Init
call ieee_set_halting_mode(ieee_usual, halting)
call MPI_Comm_rank(MPI_COMM_WORLD, me)
call MPI_Comm_size(MPI_COMM_WORLD, ranks)
call test_full(.true., 'hdfor_written_mpi_unfinished_close.h5')
call test_full(.false., 'hdfor_written_mpi_unfinished_flush.h5')
call test_superblock('hdfor_written_mpi_unfinished_superblock.h5')
call test_abandon('hdfor_written_mpi_unfinished_abandon.h5')
call test_full_at_data('hdfor_written_mpi_unfinished_data.h5')
call test_refused('hdfor_written_mpi_unfinished_refused.h5')
call test_text('hdfor_written_mpi_unfinished_text.h5')
call MPI_Allreduce(failures, all_failures, 1, MPI_INTEGER, MPI_SUM, MPI_COMM_WORLD)
if (me == 0 .and. all_failures == 0) print '(A,I0,A,I0,A)', 'hdfor_test_mpi_unfinished: ok (', checks, ' checks, ', ranks, &
                                          ' ranks)'
call MPI_Finalize
if (all_failures > 0) error stop 'hdfor_test_mpi_unfinished: failed'
contains
   subroutine check(passed, what)
   !< Count a check, and tell which one failed.
   logical,      intent(in) :: passed !< The check holds.
   character(*), intent(in) :: what   !< What is checked.

   checks = checks + 1
   if (passed) return
   failures = failures + 1
   print '(A,I0,A)', 'rank ', me, ' failed: '//what
   endsubroutine check

   function disk() result(store)
   !< The store of the ranks, on the disk that fills up.
   type(full_disk) :: store !< The store.

   store%mpi_store = mpi_store(MPI_COMM_WORLD%MPI_VAL)
   endfunction disk

   subroutine write_data(f)
   !< A dataset of 1000 reals for each rank, each written by its owner: 8000 bytes a rank.
   type(hdf5_file), intent(inout) :: f       !< The file.
   type(hdf5_error)               :: error   !< The error.
   real(R8P)                      :: x(1000) !< The data.
   integer(I4P)                   :: r       !< Counter.
   character(8)                   :: name    !< Name of a dataset.

   x = real(me, R8P)
   do r = 0, ranks - 1
      write(name, '(A,I0)') '/rank_', r
      call f%declare(trim(name), 0._R8P, [1000_I8P], error, owner=r)
   enddo
   write(name, '(A,I0)') '/rank_', me
   call f%write(trim(name), x, error)
   call check(.not.error%failed(), 'data written: '//trim(error%message))
   endsubroutine write_data

   logical function signed(filename)
   !< Return, on every rank, whether the file has the HDF5 signature, as rank 0 sees it once the file is closed.
   character(*), intent(in) :: filename !< The file.
   logical                  :: found    !< What rank 0 found.

   call MPI_Barrier(MPI_COMM_WORLD)
   found = .false.
   if (me == 0) found = is_hdf5(filename)
   call MPI_Bcast(found, 1, MPI_LOGICAL, 0, MPI_COMM_WORLD)
   signed = found
   endfunction signed

   subroutine delete(filename)
   !< Delete a file. Rank 0 does it.
   character(*), intent(in) :: filename !< Its name.
   integer                  :: unit, ios !< The file, its status.

   call MPI_Barrier(MPI_COMM_WORLD)
   if (me == 0) then
      open(newunit=unit, file=filename, status='old', iostat=ios)
      if (ios == 0) close(unit, status='delete')
   endif
   call MPI_Barrier(MPI_COMM_WORLD)
   endsubroutine delete

   subroutine test_full(at_close, filename)
   !< The disk is full on rank 0 when the metadata are written: at close, or at flush and then close.
   logical,      intent(in) :: at_close !< At close; else at flush.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   character(:), allocatable :: what    !< Which one.

   what = trim(merge('full at close', 'full at flush', at_close))
   limit = 8000_I8P * ranks + 100_I8P ! the data fit, their metadata do not
   call f%create(filename, error, store=disk())
   call write_data(f)
   if (.not.at_close) then
      call f%flush(error)
      call check(error%failed(), what//': flush fails on every rank')
   endif
   call f%close(error)
   call check(error%failed(), what//': close fails on every rank')
   call check(.not.signed(filename), what//': no signature')
   limit = huge(1_I8P)
   call delete(filename)
   endsubroutine test_full

   subroutine test_superblock(filename)
   !< The superblock cannot be written by rank 0.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.

   superblock_fails = .true.
   call f%create(filename, error, store=disk())
   call write_data(f)
   call f%close(error)
   call check(error%failed(), 'superblock: close fails on every rank')
   call check(.not.signed(filename), 'superblock: no signature')
   superblock_fails = .false.
   call delete(filename)
   endsubroutine test_superblock

   subroutine test_abandon(filename)
   !< The last rank alone gives the file up.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call write_data(f)
   if (me == ranks - 1) call f%abandon(error)
   call f%close(error)
   call check(error%failed(), 'abandon: close fails on every rank')
   call check(.not.signed(filename), 'abandon: no signature')
   call delete(filename)
   endsubroutine test_abandon

   subroutine test_full_at_data(filename)
   !< The disk is full on rank 0 when it writes its data: its write fails while writing, and close fails on every rank.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   real(R8P)                :: x(1000)  !< The data.
   integer(I4P)             :: r        !< Counter.
   character(8)             :: name     !< Name of a dataset.

   limit = 1000_I8P ! no dataset of rank 0 fits
   call f%create(filename, error, store=disk())
   do r = 0, ranks - 1
      write(name, '(A,I0)') '/rank_', r
      call f%declare(trim(name), 0._R8P, [1000_I8P], error, owner=r)
   enddo
   x = 1._R8P
   write(name, '(A,I0)') '/rank_', me
   call f%write(trim(name), x, error)
   if (me == 0) call check(error%code == HDF5_ERROR_IO, 'full at data: the write of rank 0 fails: '//trim(error%message))
   call f%close(error)
   call check(error%failed(), 'full at data: close fails on every rank')
   call check(.not.signed(filename), 'full at data: no signature')
   limit = huge(1_I8P)
   call delete(filename)
   endsubroutine test_full_at_data

   subroutine test_refused(filename)
   !< A write refused before any byte, on the last rank (another shape): the file stays sound on every rank.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call write_data(f)
   call f%declare('/late', 0._R8P, [5_I8P], error, owner=ranks - 1)
   if (me == ranks - 1) then
      call f%write('/late', [1._R8P, 2._R8P], error)
      call check(error%code == HDF5_ERROR_SHAPE, 'refused: another shape: '//trim(error%message))
   endif
   call f%close(error)
   call check(.not.error%failed(), 'refused: close succeeds on every rank: '//trim(error%message))
   call check(signed(filename), 'refused: a good file')
   call delete(filename)
   endsubroutine test_refused

   subroutine test_text(filename)
   !< Text declared by every rank, written by its owner, the last rank; text not declared, refused.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   character(12)            :: names(3) !< Texts.

   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call f%declare('/names', repeat(' ', 12), [3_I8P], error, owner=ranks - 1)
   call check(.not.error%failed(), 'text declared: '//trim(error%message))
   if (me == ranks - 1) then
      call f%write('/names', [character(12) :: 'block', 'pressure', 'velocity'], error)
      call check(.not.error%failed(), 'text written by its owner: '//trim(error%message))
   endif
   call f%close(error)
   call check(.not.error%failed(), 'text: closed '//trim(error%message))
   call MPI_Barrier(MPI_COMM_WORLD)
   if (me == 0) then
      call f%open(filename, error)
      call f%read('/names', names, error)
      call check(.not.error%failed() .and. names(1) == 'block' .and. names(2) == 'pressure' .and. names(3) == 'velocity', &
                 'text read back: '//trim(error%message))
      call f%close(error)
   endif
   call delete(filename)
   if (ranks == 1) return
   call f%create(filename, error, store=mpi_store(MPI_COMM_WORLD%MPI_VAL))
   call f%write('/names', [character(12) :: 'block'], error)
   call check(error%code == HDF5_ERROR_STATE, 'text not declared, refused: '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed(), 'text not declared: refused before any byte, close succeeds: '//trim(error%message))
   call delete(filename)
   endsubroutine test_text
endprogram hdfor_test_mpi_unfinished
