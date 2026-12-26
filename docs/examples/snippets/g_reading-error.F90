use hdfor, only : hdf5_error, hdf5_file
type(hdf5_error) :: error

call file%open('flow.h5.missing', error)
if (error%failed()) print '(A)', trim(error%message)
