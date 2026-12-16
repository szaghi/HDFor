!< HDFor example: read datasets and attributes.
program read_file
use hdfor, only : hdf5_error, hdf5_file
use penf, only : I4P, I8P, R8P
implicit none
type(hdf5_file)           :: file          !< The file.
type(hdf5_error)          :: error         !< What went wrong.
integer(I4P)              :: cell(5,3)     !< Numbers of the cells.
real(R8P), allocatable    :: pressure(:,:) !< The pressure.
integer(I8P), allocatable :: n(:)          !< Dimensions.
real(R8P)                 :: time          !< The time.
character(8)              :: unit          !< Unit of the pressure.
character(:), allocatable :: name          !< Name of the case.

call file%open('flow.h5')
!region read
call file%read('/fields/cell', cell)                         ! a variable of the shape of the dataset
call file%read_allocatable('/fields/pressure', pressure)     ! one that takes it
print '(A,2I3,A,F9.1)', 'shape', shape(pressure), ', last value', pressure(5,3)
!endregion read
!region attributes
call file%read('/', time, attribute='time')
call file%read_allocatable('/', name, attribute='case')
call file%read('/fields/pressure', unit, attribute='unit')
print '(3A,F5.2)', name, ', pressure in ', trim(unit)//', time', time
!endregion attributes
!region ask
call file%dims('/fields/pressure', n)
print '(2A,2I3)', trim(file%kind_of('/fields/pressure')), ' of dimensions', n
!endregion ask
!region error
call file%read('/fields/pressure', cell, error)
if (error%failed()) print '(A)', trim(error%message)
!endregion error
call file%close
endprogram read_file
!run read_file read_file
