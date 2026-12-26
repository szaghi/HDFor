use hdfor, only : hdf5_file
type(hdf5_file) :: file

call file%open('flow.h5')
if (file%has('/fields/pressure')) print *, file%kind_of('/fields/pressure')
call file%close
