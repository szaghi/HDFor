!< HDFor example: is this an HDF5 file?
program quickstart
!region body
use hdfor, only : hdf5_error, is_hdf5
implicit none
type(hdf5_error) :: error !< What went wrong.

print '(A,L2)', 'pressure.h5:', is_hdf5('pressure.h5')
print '(A,L2)', 'notes.txt:  ', is_hdf5('notes.txt')
if (.not.is_hdf5('missing.h5', error=error)) then
   if (error%failed()) print '(A)', 'missing.h5:  '//trim(error%message)
endif
!endregion body
endprogram quickstart
!run quickstart quickstart
