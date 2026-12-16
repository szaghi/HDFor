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
