call file%create('plate.h5')
call file%write('/x', x)
call file%write('/y', y)
call file%write('/temperature', temperature)
call file%close
