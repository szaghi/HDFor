call file%create('results.h5')
call file%write('/pressure', pressure)
call file%write('/iteration', 1200_I4P)
call file%write('/title', 'channel flow')
call file%close
