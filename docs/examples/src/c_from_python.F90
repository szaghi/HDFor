!< HDFor cookbook: a file written by h5py, with what HDFor reads and what it does not.
program c_from_python
use hdfor, only : hdf5_error, hdf5_file
use penf, only : I4P, R8P
implicit none
type(hdf5_file)           :: file             !< The file.
type(hdf5_error)          :: error            !< The error.
character(:), allocatable :: names(:)         !< What it holds.
real(R8P), allocatable    :: temperature(:,:) !< A field.
character(32)             :: text             !< A text.
integer(I4P), allocatable :: counts(:)        !< Integers.
integer(I4P)              :: i                !< Counter.

!region read
call file%open('from_python.h5')
call file%names('/', names)
do i = 1, size(names)
   print '(A)', names(i)//' '//trim(file%kind_of(names(i)))
enddo
call file%read_allocatable('temperature', temperature)
print '(A,*(1X,I0))', 'shape of temperature:', shape(temperature)
call file%read('temperature', text, attribute='unit')
print '(A)', 'unit: '//trim(text)
call file%read('temperature', text, attribute='note', error=error)
print '(A)', 'note: '//trim(error%message)
call file%read_allocatable('count', counts, error)
print '(A)', 'count: '//trim(error%message)
call file%close
!endregion read
endprogram c_from_python
!run c_from_python c_from_python
