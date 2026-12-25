!< HDFor cookbook: walk a file nobody described to you.
program c_walk
use hdfor, only : hdf5_error, hdf5_file, hdf5_info
use penf, only : I8P
implicit none
type(hdf5_file)           :: file     !< The file.
type(hdf5_error)          :: error    !< The error.
type(hdf5_info)           :: about    !< What is known of an object.
character(:), allocatable :: list(:)  !< Every object of the file.
integer(I8P), allocatable :: dims(:)  !< Dimensions of a dataset.
character(64)             :: shape_   !< Them, as text.
integer                   :: i        !< Counter.

!region walk
call file%open('flow.h5', error)
if (error%failed()) error stop error%message
call file%info('/', about, error)
print '(A,I0,A,I0)', 'flow.h5: ', about%file_size, ' bytes, superblock ', about%superblock
call file%visit('/', list, error)                      ! every object once, depth first, by name
do i = 1, size(list)
   call file%info(trim(list(i)), about, error)
   if (about%kind == 'group') then
      print '(A)', trim(list(i))//'/'
      cycle
   endif
   call file%dims(trim(list(i)), dims, error)
   write(shape_, '(*(I0,:,"x"))') dims
   print '(A,T20,A,T26,A,T38,A,T50,I0,A)', trim(list(i)), trim(about%kind), trim(shape_), trim(about%layout), &
                                           about%storage, ' bytes'
enddo
call file%close
!endregion walk
endprogram c_walk
!run walk c_walk
