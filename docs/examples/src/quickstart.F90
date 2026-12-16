!< HDFor example: an array written to a file and read back.
program quickstart
!region body
use hdfor, only : hdf5_file
use penf, only : R8P
implicit none
type(hdf5_file)        :: file                        !< The file.
real(R8P)              :: pressure(4,3) = 101325._R8P !< A field.
real(R8P), allocatable :: again(:,:)                  !< The same, read back.

call file%create('results.h5')
call file%write('/fields/pressure', pressure)                 ! the group is made by the path
call file%write('/fields/pressure', 'Pa', attribute='unit')
call file%close

call file%open('results.h5')
call file%read_allocatable('/fields/pressure', again)
call file%close
print '(A,2(1X,I0),A,F9.1)', 'shape', shape(again), ', mean', sum(again) / size(again)
!endregion body
endprogram quickstart
!run quickstart quickstart
