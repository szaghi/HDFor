!< HDFor tutorial, chapter 3: the plate in time, a group for each instant.
program t03_groups
use hdfor, only : hdf5_file
use penf, only : I4P, R8P
implicit none
type(hdf5_file)           :: file               !< The file.
real(R8P)                 :: temperature(40,20) !< Temperature, K.
real(R8P)                 :: time               !< Time, s.
character(16)             :: group              !< Path of a group.
character(8)              :: unit               !< Unit of the temperature.
character(:), allocatable :: names(:)           !< What a group holds.
integer(I4P)              :: n                  !< Counter.

temperature = 300._R8P
temperature(1,:) = 400._R8P
!region write
call file%create('steps.h5')
call file%write('/', 'a plate heated on one side', attribute='title')
do n = 1, 3
   call heat(temperature, 100)
   write(group, '(A,I4.4)') '/step_', n
   call file%write(trim(group)//'/temperature', temperature)
   call file%write(trim(group)//'/temperature', 'K', attribute='unit')
   call file%write(trim(group), 0.5_R8P * n, attribute='time')
enddo
call file%close
!endregion write
!region read
call file%open('steps.h5')
call file%names('/', names)
do n = 1, size(names)
   call file%read(names(n), time, attribute='time')
   call file%read(trim(names(n))//'/temperature', temperature)
   call file%read(trim(names(n))//'/temperature', unit, attribute='unit')
   print '(A,F4.1,A,F8.3,1X,A)', trim(names(n))//': time', time, ' s, mean', sum(temperature) / size(temperature), trim(unit)
enddo
call file%close
!endregion read
contains
   subroutine heat(t, steps)
   !< Let the heat diffuse for some steps.
   real(R8P),    intent(inout) :: t(:,:) !< Temperature, K.
   integer(I4P), intent(in)    :: steps  !< How many.
   integer(I4P)                :: s      !< Counter.

   do s = 1, steps
      t(2:39,2:19) = t(2:39,2:19) + 0.2_R8P * (t(1:38,2:19) + t(3:40,2:19) + t(2:39,1:18) + t(2:39,3:20) - 4._R8P * t(2:39,2:19))
      t(:,1) = t(:,2)
      t(:,20) = t(:,19)
   enddo
   endsubroutine heat
endprogram t03_groups
!run t03 t03_groups
