!< HDFor tutorial, chapter 5: the same field, compressed.
program t05_compression
use hdfor, only : hdf5_file
use penf, only : I4P, I8P, R4P, R8P
implicit none
integer(I4P), parameter :: N = 500              !< Points along each side.
type(hdf5_file)         :: file                 !< The file.
real(R8P)               :: temperature(N,N)     !< Temperature, K.
integer(I4P)            :: material(N,N)        !< Material of each point.
integer(I4P)            :: i, j                 !< Counters.

do j = 1, N
   do i = 1, N
      temperature(i,j) = 300._R8P + 100._R8P * exp(-0.004_R8P * i) * (1._R8P - 2.e-6_R8P * j**2)
      material(i,j) = 1 + (i / 200) + (j / 300)
   enddo
enddo
!region write
call file%create('plain.h5')
call file%write('/temperature', temperature)
call file%close
call file%create('double.h5')
call file%write('/temperature', temperature, compression=6)
call file%close
call file%create('single.h5')
call file%write('/temperature', real(temperature, R4P), compression=6)
call file%close
call file%create('material.h5')
call file%write('/material', material, compression=6)
call file%close
!endregion write
call tell('temperature, as it is            ', 'plain.h5', 8_I8P * N**2)
call tell('temperature, compressed          ', 'double.h5', 8_I8P * N**2)
call tell('in single precision, compressed  ', 'single.h5', 4_I8P * N**2)
call tell('material (integers), compressed  ', 'material.h5', 4_I8P * N**2)
contains
   subroutine tell(what, filename, data)
   !< Print how much of the data a file takes.
   character(*), intent(in) :: what     !< What the file holds.
   character(*), intent(in) :: filename !< Its name.
   integer(I8P), intent(in) :: data     !< Bytes of the array.
   integer(I8P)             :: bytes    !< Bytes of the file.

   inquire(file=filename, size=bytes)
   print '(A,F6.1,A)', what, 100._R8P * bytes / data, ' % of the array'
   endsubroutine tell
endprogram t05_compression
!run t05 t05_compression
