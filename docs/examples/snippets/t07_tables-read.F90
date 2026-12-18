call file%open('sensors.h5')
call file%members('/sensors', members)
call file%read_allocatable('/sensors', kelvin, member='reading')
call file%close
