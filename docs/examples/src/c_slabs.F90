!< HDFor cookbook: a field written by slabs and read by parts, never whole in memory.
program c_slabs
use hdfor, only : hdf5_dataset, hdf5_error, hdf5_file
use penf, only : I8P, R8P
implicit none
integer(I8P), parameter :: nx = 600_I8P      !< Points along x.
integer(I8P), parameter :: ny = 400_I8P      !< Points along y.
integer(I8P), parameter :: slab = 50_I8P     !< Columns computed at once.
type(hdf5_file)         :: file              !< The file.
type(hdf5_dataset)      :: field             !< The dataset.
type(hdf5_error)        :: error             !< The error.
real(R8P), allocatable  :: columns(:,:)      !< A slab of the field.
real(R8P)               :: corner(3,2)       !< A part read back.
real(R8P)               :: row(nx / 100_I8P) !< Every hundredth point of a row.
integer(I8P)            :: first, i, j       !< Counters.

!region write
call file%create('slabs.h5')
call file%declare('/temperature', 0._R8P, [nx, ny], compression=6)
field = file%dataset('/temperature')
allocate(columns(nx, slab))
do first = 1, ny, slab                        ! one slab at a time: the field is never whole in memory
   do j = 1, slab
      do i = 1, nx
         columns(i,j) = 300._R8P + real(i, R8P) / 10._R8P + real(first + j - 1, R8P)
      enddo
   enddo
   call file%write(field, columns, start=[1_I8P, first])
enddo
call file%close
!endregion write

!region read
call file%open('slabs.h5')
field = file%dataset('/temperature')
call file%read(field, corner, start=[1_I8P, 1_I8P])                  ! the first 3 x 2 points
print '(A,6F8.1)', 'corner:', corner
call file%read(field, row, start=[1_I8P, 200_I8P], stride=[100_I8P, 1_I8P], error=error)
print '(A,6F8.1)', 'row 200, every hundredth point:', row
call file%read(field, row, start=[1_I8P, 500_I8P], error=error)    ! beyond the field
print '(A)', trim(error%message)
call file%close
!endregion read
endprogram c_slabs
!run c_slabs c_slabs
