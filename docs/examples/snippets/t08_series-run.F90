do step = 1, 30
   t = 300._R8P + step                             ! the field of the step, as a solver gives it
   call file%append(series, t, error)              ! one slice more: the dataset is [40, 20, step]
   call file%append(times, [0.5_R8P * step], error)
   if (mod(step, 10) == 0) call file%flush(error)  ! readable up to here, even if the job is killed
   if (step == 25) error stop 'the time of the job is over'
enddo
call file%close
