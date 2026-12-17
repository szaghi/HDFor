!< HDFor test: a file that cannot be finished must not look like a good one.
module hdfor_test_unfinished_store
!< A file of the system that fills up: writes beyond `limit` bytes fail, as on a full disk, and so does the write of the superblock
!< when `superblock_fails`. The settings are of the module: the file keeps its own copy of the store it is given.
use hdfor, only : hdf5_error, HDF5_ERROR_IO
use hdfor_store, only : stream_store
use penf, only : I1P, I8P, R8P
implicit none
private
public :: full_disk
public :: limit
public :: superblock_fails

integer(I8P) :: limit = huge(1_I8P)    !< Bytes the disk takes.
logical      :: superblock_fails = .false. !< The write at byte 0 fails.

type, extends(stream_store) :: full_disk
   !< A file of the system that fills up.
   contains
      procedure, pass(self) :: write_I1P => full_write_I1P !< Write bytes, unless the disk is full.
      procedure, pass(self) :: write_R8P => full_write_R8P !< Write reals, unless the disk is full.
endtype full_disk

contains
   subroutine full_write_I1P(self, position, x, n, error)
   !< Write bytes, unless the disk is full.
   class(full_disk), intent(inout) :: self     !< The store.
   integer(I8P),     intent(in)    :: position !< Byte of the first one, from 0.
   integer(I8P),     intent(in)    :: n        !< How many.
   integer(I1P),     intent(in)    :: x(n)     !< The bytes.
   type(hdf5_error), intent(inout) :: error    !< The error.

   if (position + n > limit .or. (position == 0_I8P .and. superblock_fails)) then
      call error%set(HDF5_ERROR_IO, 'no space left on the device (test)')
      return
   endif
   call self%stream_store%write_I1P(position, x, n, error)
   endsubroutine full_write_I1P

   subroutine full_write_R8P(self, position, x, n, error)
   !< Write reals, unless the disk is full.
   class(full_disk), intent(inout) :: self     !< The store.
   integer(I8P),     intent(in)    :: position !< Byte of the first one, from 0.
   integer(I8P),     intent(in)    :: n        !< How many.
   real(R8P),        intent(in)    :: x(n)     !< The reals.
   type(hdf5_error), intent(inout) :: error    !< The error.

   if (position + 8_I8P * n > limit) then
      call error%set(HDF5_ERROR_IO, 'no space left on the device (test)')
      return
   endif
   call self%stream_store%write_R8P(position, x, n, error)
   endsubroutine full_write_R8P
endmodule hdfor_test_unfinished_store

program hdfor_test_unfinished
!< HDFor test: a file that cannot be finished must not look like a good one.
!<
!< The disk fills up while the metadata are written at `close`, or at `flush`; the superblock cannot be written; the program
!< gives the file up (`abandon`). Each time the call fails, and the file does not have the HDF5 signature: a reader refuses it
!< instead of reading what is not there.
use hdfor
use hdfor_test_unfinished_store, only : full_disk, limit, superblock_fails
use penf, only : I4P, I8P, R8P
implicit none
integer(I4P) :: checks = 0   !< Checks done.
integer(I4P) :: failures = 0 !< Checks failed.

call test_full_at_close('hdfor_written_unfinished_close.h5')
call test_full_at_flush('hdfor_written_unfinished_flush.h5')
call test_superblock('hdfor_written_unfinished_superblock.h5')
call test_abandon('hdfor_written_unfinished_abandon.h5')
call test_full_at_data('hdfor_written_unfinished_data.h5')
call test_refused('hdfor_written_unfinished_refused.h5')
call test_room('hdfor_written_unfinished_room.h5')
if (failures > 0) error stop 'hdfor_test_unfinished: failed'
print '(A,I0,A)', 'hdfor_test_unfinished: ok (', checks, ' checks)'
contains
   subroutine check(passed, what)
   !< Count a check, and tell which one failed.
   logical,      intent(in) :: passed !< The check passed.
   character(*), intent(in) :: what   !< What was checked.

   checks = checks + 1_I4P
   if (.not.passed) then
      failures = failures + 1_I4P
      print '(A)', 'FAILED: '//what
   endif
   endsubroutine check

   subroutine write_data(f)
   !< Three datasets of 1000 reals: 24000 bytes of data.
   type(hdf5_file), intent(inout) :: f     !< The file.
   type(hdf5_error)               :: error !< The error.
   real(R8P)                      :: x(1000) !< The data.

   x = 1._R8P
   call f%write('/a', x, error)
   call f%write('/b', x, error)
   call f%write('/c', x, error)
   call check(.not.error%failed(), 'data written: '//trim(error%message))
   endsubroutine write_data

   subroutine test_full_at_close(filename)
   !< The disk is full when the metadata are written, at close.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.

   limit = 24100_I8P ! the data fit, their metadata do not
   call f%create(filename, error, store=full_disk())
   call write_data(f)
   call f%close(error)
   call check(error%code == HDF5_ERROR_IO, 'full at close: close fails: '//trim(error%message))
   call check(.not.is_hdf5(filename), 'full at close: no signature')
   limit = huge(1_I8P)
   call delete(filename)
   endsubroutine test_full_at_close

   subroutine test_full_at_flush(filename)
   !< The disk is full when the metadata are written, at flush: flush fails, and close too.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.

   limit = 24100_I8P
   call f%create(filename, error, store=full_disk())
   call write_data(f)
   call f%flush(error)
   call check(error%code == HDF5_ERROR_IO, 'full at flush: flush fails: '//trim(error%message))
   call check(.not.is_hdf5(filename), 'full at flush: no signature after flush')
   call f%close(error)
   call check(error%failed(), 'full at flush: close fails')
   call check(.not.is_hdf5(filename), 'full at flush: no signature after close')
   limit = huge(1_I8P)
   call delete(filename)
   endsubroutine test_full_at_flush

   subroutine test_superblock(filename)
   !< The superblock cannot be written.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.

   superblock_fails = .true.
   call f%create(filename, error, store=full_disk())
   call write_data(f)
   call f%close(error)
   call check(error%code == HDF5_ERROR_IO, 'superblock: close fails: '//trim(error%message))
   call check(.not.is_hdf5(filename), 'superblock: no signature')
   superblock_fails = .false.
   call delete(filename)
   endsubroutine test_superblock

   subroutine test_abandon(filename)
   !< The program gives the file up.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.

   call f%abandon(error)
   call check(error%code == HDF5_ERROR_STATE, 'abandon: a file not open is refused: '//trim(error%message))
   call f%create(filename, error)
   call write_data(f)
   call f%abandon(error)
   call check(.not.error%failed(), 'abandon: '//trim(error%message))
   call f%flush(error)
   call check(error%code == HDF5_ERROR_STATE, 'abandon: flush fails: '//trim(error%message))
   call f%close(error)
   call check(error%code == HDF5_ERROR_STATE, 'abandon: close fails: '//trim(error%message))
   call check(.not.is_hdf5(filename), 'abandon: no signature')
   call delete(filename)
   endsubroutine test_abandon

   subroutine test_full_at_data(filename)
   !< The disk is full when the data are written: the write fails while writing, and the file is not finished.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   real(R8P)                :: x(1000)  !< The data.

   x = 1._R8P
   limit = 5000_I8P ! the first 8000 bytes of data do not fit
   call f%create(filename, error, store=full_disk())
   call f%write('/a', x, error)
   call check(error%code == HDF5_ERROR_IO, 'full at data: the write fails: '//trim(error%message))
   call f%close(error)
   call check(error%failed(), 'full at data: close fails: '//trim(error%message))
   call check(.not.is_hdf5(filename), 'full at data: no signature')
   limit = huge(1_I8P)
   call delete(filename)
   endsubroutine test_full_at_data

   subroutine test_refused(filename)
   !< A write refused before any byte: the file stays sound, the dataset never written reads as zeros.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.
   real(R8P)                :: x(4)     !< The data.
   real(R8P)                :: y(5)     !< The dataset read back.

   x = 1._R8P
   call f%create(filename, error)
   call f%declare('/x', 0._R8P, [5_I8P], error)
   call f%write('/x', x, error)
   call check(error%code == HDF5_ERROR_SHAPE, 'refused: another shape: '//trim(error%message))
   call f%close(error)
   call check(.not.error%failed() .and. is_hdf5(filename), 'refused: close succeeds, a good file '//trim(error%message))
   call f%open(filename, error)
   y = 9._R8P
   call f%read('/x', y, error)
   call check(.not.error%failed() .and. all(y == 0._R8P), 'refused: the dataset reads as zeros '//trim(error%message))
   call f%close(error)
   call delete(filename)
   endsubroutine test_refused

   subroutine test_room(filename)
   !< With room enough, the same store gives a good file: the failures above are the disk's.
   character(*), intent(in) :: filename !< The file.
   type(hdf5_file)          :: f        !< The file.
   type(hdf5_error)         :: error    !< The error.

   call f%create(filename, error, store=full_disk())
   call write_data(f)
   call f%close(error)
   call check(.not.error%failed() .and. is_hdf5(filename), 'room enough: a good file '//trim(error%message))
   call delete(filename)
   endsubroutine test_room

   subroutine delete(filename)
   !< Delete a file.
   character(*), intent(in) :: filename !< The file.
   integer(I4P)             :: unit     !< Its unit.
   integer(I4P)             :: ios      !< Status.

   open(newunit=unit, file=filename, status='old', iostat=ios)
   if (ios == 0_I4P) close(unit, status='delete')
   endsubroutine delete
endprogram hdfor_test_unfinished
