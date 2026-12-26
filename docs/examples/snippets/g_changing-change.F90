call f%open('run.h5', error, action='readwrite')
call f%write('/results/step_200/pressure', p, error)
call f%delete('/results', error, attribute='last_step')      ! replaced: deleted, written again
call f%write('/results', 200_I4P, error, attribute='last_step')
call f%close(error)
