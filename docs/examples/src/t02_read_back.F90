!< HDFor tutorial, chapter 2: the plate read back by a program that does not know its size.
program t02_read_back
use hdfor, only : hdf5_file
use penf, only : I8P, R8P
implicit none
type(hdf5_file)           :: file             !< The file.
real(R8P), allocatable    :: temperature(:,:) !< Temperature, K.
integer(I8P), allocatable :: n(:)             !< Dimensions.

call file%open('plate.h5')
!region ask
print '(A)', 'kind: '//trim(file%kind_of('/temperature'))
call file%dims('/temperature', n)
print '(A,*(1X,I0))', 'dimensions:', n
!endregion ask
!region read
call file%read_allocatable('/temperature', temperature)
print '(A,*(1X,I0))', 'shape:', shape(temperature)
print '(A,2F9.3)', 'from coldest to hottest:', minval(temperature), maxval(temperature)
!endregion read
call file%close
endprogram t02_read_back
!run t02 t02_read_back
