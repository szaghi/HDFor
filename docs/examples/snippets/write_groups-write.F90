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
