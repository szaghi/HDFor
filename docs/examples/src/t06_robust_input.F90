!< HDFor tutorial, chapter 6: a program that survives its input.
program t06_robust_input
use hdfor, only : hdf5_error, hdf5_file, HDF5_ERROR_CHECKSUM, HDF5_ERROR_KIND, HDF5_ERROR_NOT_FOUND, HDF5_ERROR_OPEN, &
                  HDF5_OK
use penf, only : I1P, I4P, R8P
implicit none
real(R8P), allocatable :: temperature(:,:) !< Temperature, K.
logical                :: is_read          !< It was read.

call damage('plate.h5', 'damaged.h5')
call read_temperature('missing.h5', '/temperature', is_read)
call read_temperature('plate.h5', '/pressure', is_read)
call read_temperature('notes.txt', '/temperature', is_read)
call read_temperature('damaged.h5', '/temperature', is_read)
call read_temperature('plate.h5', '/temperature', is_read)
contains
   !region read
   subroutine read_temperature(filename, path, is_read)
   !< Read the temperature from whatever the user gives.
   character(*), intent(in)  :: filename !< Name of the file.
   character(*), intent(in)  :: path     !< Path of the dataset.
   logical,      intent(out) :: is_read  !< It was read.
   type(hdf5_file)           :: file     !< The file.
   type(hdf5_error)          :: error    !< The error.

   call file%open(filename, error)
   if (.not.error%failed()) call file%read_allocatable(path, temperature, error)
   is_read = .not.error%failed()
   select case(error%code)
   case(HDF5_ERROR_OPEN)
      print '(A)', filename//': check the name'
   case(HDF5_ERROR_NOT_FOUND)
      print '(A)', filename//': it has no '//path
   case(HDF5_ERROR_KIND)
      print '(A)', filename//': not in double precision'
   case(HDF5_ERROR_CHECKSUM)
      print '(A)', filename//': damaged, copy it again'
   case(HDF5_OK)
      print '(A,F8.3)', filename//': read, the hottest point at', maxval(temperature)
   case default
      print '(A)', filename//': '//trim(error%message)
   endselect
   call file%close ! closing a file that is not open is not an error
   endsubroutine read_temperature
   !endregion read

   subroutine damage(from, to)
   !< Copy a file and change a byte of its metadata, which are at its end.
   character(*), intent(in)  :: from     !< The file.
   character(*), intent(in)  :: to       !< The copy.
   integer(I1P), allocatable :: bytes(:) !< Its bytes.
   integer(I4P)              :: unit     !< Logical unit.
   integer(I4P)              :: n        !< Their number.

   open(newunit=unit, file=from, access='stream', form='unformatted', status='old', action='read')
   inquire(unit=unit, size=n)
   allocate(bytes(n))
   read(unit) bytes
   close(unit)
   bytes(n-20) = not(bytes(n-20))
   open(newunit=unit, file=to, access='stream', form='unformatted', status='replace', action='write')
   write(unit) bytes
   close(unit)
   endsubroutine damage
endprogram t06_robust_input
!run t06 t06_robust_input
