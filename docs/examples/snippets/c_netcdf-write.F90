call file%create('climate.nc', error, track_order=.true.)  ! netCDF shows variables in the order they were made
call file%write('/time', time, error)
call file%write('/lat', lat, error)
call file%write('/lon', lon, error)
call file%set_scale('/time', error)                         ! each coordinate a dimension
call file%set_scale('/lat', error)
call file%set_scale('/lon', error)
call file%write('/time', 'days since 2026-01-01', error, attribute='units')
call file%write('/lat', 'degrees_north', error, attribute='units')
call file%write('/lon', 'degrees_east', error, attribute='units')
call file%write('/temperature', temperature, error)
call file%write('/temperature', 'K', error, attribute='units')
call file%attach_scales('/temperature', ['/lon ', '/lat ', '/time'], error)  ! the dimensions, the fastest first
call file%close(error)
if (error%failed()) error stop error%message
