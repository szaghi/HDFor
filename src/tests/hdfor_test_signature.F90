!< HDFor test: the signature is found at every byte the format allows, and nowhere else.
program hdfor_test_signature
!< HDFor test: the signature is found at every byte the format allows, and nowhere else.
use hdfor, only : hdf5_error, is_hdf5, HDF5_ERROR_OPEN, HDF5_OK
use penf, only : I1P, I4P
implicit none
character(*), parameter :: FILENAME = 'hdfor_test_signature.tmp'                             !< Scratch file.
integer(I1P), parameter :: SIGNATURE(8) = [-119_I1P, 72_I1P, 68_I1P, 70_I1P, 13_I1P, 10_I1P, 26_I1P, 10_I1P]
integer(I4P)            :: checks !< Checks done.
integer(I4P)            :: failed !< Checks failed.
type(hdf5_error)        :: error  !< The error.

checks = 0
failed = 0
call write_file(offset=0, trailing=40)
call check(is_hdf5(FILENAME), 'the signature at byte 0')
call write_file(offset=0, trailing=0)
call check(is_hdf5(FILENAME), 'a file of the 8 bytes of the signature')
call write_file(offset=512, trailing=40)
call check(is_hdf5(FILENAME), 'a user block of 512 bytes')
call write_file(offset=4096, trailing=40)
call check(is_hdf5(FILENAME), 'a user block of 4096 bytes')
call write_file(offset=256, trailing=1000)
call check(.not.is_hdf5(FILENAME), 'the signature at byte 256, where the format does not allow it')
call write_file(offset=1536, trailing=1000)
call check(.not.is_hdf5(FILENAME), 'the signature at byte 1536, where the format does not allow it')
call write_file(offset=0, trailing=0, length=7)
call check(.not.is_hdf5(FILENAME, error=error), 'a file of the first 7 bytes of the signature')
call check(error%code == HDF5_OK, 'a short file is not an error')
call write_file(offset=0, trailing=0, length=0)
call check(.not.is_hdf5(FILENAME, error=error), 'an empty file')
call check(error%code == HDF5_OK, 'an empty file is not an error')
call delete_file
call check(.not.is_hdf5(FILENAME), 'a file that does not exist, without error')
call check(.not.is_hdf5(FILENAME, error=error), 'a file that does not exist')
call check(error%code == HDF5_ERROR_OPEN, 'a file that does not exist is an error')
if (failed > 0) error stop 'hdfor_test_signature: failed'
print '(A,I0,A)', 'hdfor_test_signature: ok (', checks, ' checks)'
contains
   subroutine check(passed, what)
   !< Count a check, and tell which one failed.
   logical,      intent(in) :: passed !< The check holds.
   character(*), intent(in) :: what   !< What is checked.

   checks = checks + 1
   if (passed) return
   failed = failed + 1
   print '(A)', 'failed: '//what
   endsubroutine check

   subroutine write_file(offset, trailing, length)
   !< Write the scratch file: `offset` zeros, the first `length` bytes of the signature, `trailing` zeros.
   integer(I4P), intent(in)           :: offset   !< Zeros before the signature.
   integer(I4P), intent(in)           :: trailing !< Zeros after the signature.
   integer(I4P), intent(in), optional :: length   !< Bytes of the signature written (default all).
   integer(I4P)                       :: length_  !< Bytes of the signature written, local var.
   integer(I4P)                       :: unit     !< Logical unit.
   integer(I4P)                       :: i        !< Counter.

   length_ = size(SIGNATURE) ; if (present(length)) length_ = length
   open(newunit=unit, file=FILENAME, access='stream', form='unformatted', status='replace', action='write')
   write(unit) (0_I1P, i=1, offset), (SIGNATURE(i), i=1, length_), (0_I1P, i=1, trailing)
   close(unit)
   endsubroutine write_file

   subroutine delete_file()
   !< Delete the scratch file.
   integer(I4P) :: unit !< Logical unit.

   open(newunit=unit, file=FILENAME, status='old')
   close(unit, status='delete')
   endsubroutine delete_file
endprogram hdfor_test_signature
