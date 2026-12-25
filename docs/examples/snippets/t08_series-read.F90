call file%open('series.h5')
call file%read_allocatable('/temperature', field)
call file%read_allocatable('/time', time)
print '(A,3(I0,1X))', 'temperature: ', shape(field)
print '(A,F5.1,A,F7.2,A)', 'at t = ', time(size(time)), ' s, the plate is at ', field(1, 1, size(field, 3)), ' K'
call file%close
