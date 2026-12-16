call file%open('steps.h5')
call file%names('/', names)
do n = 1, size(names)
   call file%read(names(n), time, attribute='time')
   call file%read(trim(names(n))//'/temperature', temperature)
   call file%read(trim(names(n))//'/temperature', unit, attribute='unit')
   print '(A,F4.1,A,F8.3,1X,A)', trim(names(n))//': time', time, ' s, mean', sum(temperature) / size(temperature), trim(unit)
enddo
call file%close
