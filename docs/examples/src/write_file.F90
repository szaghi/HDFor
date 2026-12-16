!< HDFor example: write datasets.
program write_file
use hdfor, only : hdf5_file
use penf, only : I4P, R8P
implicit none
type(hdf5_file)        :: file          !< The file.
real(R8P)              :: pressure(4,3) !< A field.
integer(I4P)           :: i, j          !< Counters.
real(R8P), allocatable :: back(:,:)     !< The field, read back.

do j = 1, 3
   do i = 1, 4
      pressure(i,j) = 100._R8P * j + i
   enddo
enddo
!region write
call file%create('results.h5')
call file%write('/pressure', pressure)
call file%write('/iteration', 1200_I4P)
call file%write('/title', 'channel flow')
call file%close
!endregion write
call file%open('results.h5')
call file%read_allocatable('/pressure', back)
print '(A,2I2,A,L2)', 'shape', shape(back), ', equal:', all(back == pressure)
call file%close
endprogram write_file
!run write_file write_file
