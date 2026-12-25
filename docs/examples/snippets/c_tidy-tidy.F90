call file%open('results.h5', error, action='readwrite')
do n = 1, 5
   call file%delete('/step_'//achar(48 + n)//'/scratch', error)  ! not needed any more
enddo
call file%move('/step_5', '/final', error)                       ! the one to keep, under a name that says so
call file%write('/final', 5_I4P, error, attribute='step')
call file%close(error)
if (error%failed()) error stop error%message
