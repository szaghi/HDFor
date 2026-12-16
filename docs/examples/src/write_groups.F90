!< HDFor example: write groups and attributes.
program write_groups
use hdfor, only : hdf5_file
use penf, only : I4P, R8P
implicit none
type(hdf5_file)           :: file          !< The file.
real(R8P)                 :: pressure(4,3) !< A field.
integer(I4P)              :: step          !< A time step.
character(8)              :: group         !< Group of a step.
character(:), allocatable :: names(:)      !< Groups of the file.
integer(I4P)              :: i             !< Counter.

!region write
call file%create('history.h5')
call file%write('/', 'channel flow', attribute='title')
do step = 1, 3
   pressure = 100000._R8P + step
   write(group, '(A,I3.3)') 'step_', step
   call file%write('/'//trim(group)//'/pressure', pressure)               ! the group is made by the path
   call file%write('/'//trim(group)//'/pressure', 'Pa', attribute='unit')
   call file%write('/'//trim(group), 0.1_R8P*step, attribute='time')
   call file%flush                                                        ! readable up to here
enddo
call file%close
!endregion write
call file%open('history.h5')
call file%names('/', names)
print '(*(A,1X))', (names(i), i=1, size(names))
call file%close
endprogram write_groups
!run write_groups write_groups
