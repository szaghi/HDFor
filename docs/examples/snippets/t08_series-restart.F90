call file%open('series.h5', error, action='readwrite')
call file%dims('/temperature', dims, error)
print '(A,I0,A)', 'the file holds ', dims(3), ' steps'
series = file%dataset('/temperature')
times = file%dataset('/time')
do step = int(dims(3), I4P) + 1, 30                ! the run goes on from the last step written
   t = 300._R8P + step
   call file%append(series, t, error)
   call file%append(times, [0.5_R8P * step], error)
enddo
call file%close(error)
if (error%failed()) error stop error%message
