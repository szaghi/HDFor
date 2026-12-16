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
