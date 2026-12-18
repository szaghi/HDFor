call sensors%add('id', id)
call sensors%add('place', place)
call sensors%add('xy', xy)          ! two numbers a row: an array member
call sensors%add('reading', reading)
call file%create('sensors.h5')
call file%write('/sensors', sensors)
call file%close
