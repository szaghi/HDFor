!< HDFor example: is this an HDF5 file?
program quickstart
!region body
use hdfor, only : is_hdf5
use penf, only : I4P
implicit none
integer(I4P) :: error !< Error status.

print '(A,L2)', 'pressure.h5:', is_hdf5('pressure.h5')
print '(A,L2)', 'notes.txt:  ', is_hdf5('notes.txt')
if (.not.is_hdf5('missing.h5', error=error)) then
   if (error /= 0) print '(A)', 'missing.h5:  cannot be read'
endif
!endregion body
endprogram quickstart
!run quickstart quickstart
