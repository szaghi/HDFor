call file%create('plain.h5')
call file%write('/temperature', temperature)
call file%close
call file%create('double.h5')
call file%write('/temperature', temperature, compression=6)
call file%close
call file%create('single.h5')
call file%write('/temperature', real(temperature, R4P), compression=6)
call file%close
call file%create('material.h5')
call file%write('/material', material, compression=6)
call file%close
