!< HDFor tutorial, chapter 1: a plate, heated on one side, written to a file.
program t01_first_file
use hdfor, only : hdf5_file
use penf, only : I4P, R8P
implicit none
integer(I4P), parameter :: NX = 40, NY = 20     !< Points of the plate.
type(hdf5_file)         :: file                 !< The file.
real(R8P)               :: x(NX), y(NY)         !< Coordinates, m.
real(R8P)               :: temperature(NX,NY)   !< Temperature, K.
integer(I4P)            :: i, j                 !< Counters.

x = [(0.05_R8P * (i - 1), i=1, NX)]
y = [(0.05_R8P * (j - 1), j=1, NY)]
do j = 1, NY
   do i = 1, NX
      temperature(i,j) = 300._R8P + 100._R8P * exp(-x(i)) * (1._R8P - 0.5_R8P * y(j)**2)
   enddo
enddo
!region write
call file%create('plate.h5')
call file%write('/x', x)
call file%write('/y', y)
call file%write('/temperature', temperature)
call file%close
!endregion write
print '(A,2F9.3)', 'written, from coldest to hottest:', minval(temperature), maxval(temperature)
endprogram t01_first_file
!run t01 t01_first_file
