call f%create('climate.h5', error, track_order=.true.)
call f%write('/time', time, error)                ! the coordinates
call f%write('/lat', lat, error)
call f%write('/lon', lon, error)
call f%set_scale('/time', error)                  ! each a scale: its attributes CLASS and NAME
call f%set_scale('/lat', error)
call f%set_scale('/lon', error, name='longitude')
call f%write('/temperature', temperature, error)  ! temperature(lon, lat, time): the fastest first
call f%attach_scales('/temperature', ['/lon ', '/lat ', '/time'], error)
