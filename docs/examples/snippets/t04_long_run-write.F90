call file%create('long.h5')
do n = 1, 1000
   temperature = 300._R8P + n
   write(group, '(A,I4.4)') '/step_', n
   call file%write(trim(group)//'/temperature', temperature)
   if (mod(n, 10) == 0) call file%flush   ! from here on these steps are safe
   if (n == 47) error stop 'the time of the job is over'
enddo
call file%close
