!< HDFor cookbook: a file that netCDF, xarray and ParaView open with its coordinates.
program c_netcdf
use hdfor, only : hdf5_error, hdf5_file
use penf, only : R8P
implicit none
type(hdf5_file)           :: file                !< The file.
type(hdf5_error)          :: error               !< The error.
real(R8P)                 :: time(4)             !< The times, days.
real(R8P)                 :: lat(3), lon(5)      !< The coordinates, degrees.
real(R8P)                 :: temperature(5,3,4)  !< temperature(lon, lat, time), K: the fastest first.
character(:), allocatable :: list(:)             !< The scales of the temperature.
integer                   :: i, j, k             !< Counters.

time = [(real(k, R8P), k=0, 3)]
lat = [40._R8P, 45._R8P, 50._R8P]
lon = [(5._R8P * i, i=0, 4)]
do k = 1, 4
   do j = 1, 3
      do i = 1, 5
         temperature(i, j, k) = 288._R8P - 0.5_R8P * (lat(j) - 40._R8P) + 0.1_R8P * k
      enddo
   enddo
enddo
!region write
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
!endregion write
!region read
call file%open('climate.nc')
call file%scales('/temperature', list)
print '(A,*(1X,A))', 'the dimensions of temperature:', (trim(list(i)), i=1, size(list))
call file%close
!endregion read
endprogram c_netcdf
!run netcdf c_netcdf
