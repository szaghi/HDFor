!< HDFor guide, The ecosystem: coordinates as dimension scales (netCDF-4), and the scales of a dataset read back.
program g_ecosystem
use hdfor, only : hdf5_error, hdf5_file
use penf, only : R8P
implicit none
type(hdf5_file)           :: f                   !< The file.
type(hdf5_error)          :: error               !< The error.
real(R8P)                 :: time(4)             !< The times, days.
real(R8P)                 :: lat(3), lon(5)      !< The coordinates, degrees.
real(R8P)                 :: temperature(5,3,4)  !< temperature(lon, lat, time), K.
character(:), allocatable :: name                !< The name of a scale.
integer                   :: i                   !< Counter.

time = [(real(i, R8P), i=0, 3)]
lat = [40._R8P, 45._R8P, 50._R8P]
lon = [(5._R8P * i, i=0, 4)]
temperature = 288._R8P
!region scales
call f%create('climate.h5', error, track_order=.true.)
call f%write('/time', time, error)                ! the coordinates
call f%write('/lat', lat, error)
call f%write('/lon', lon, error)
call f%set_scale('/time', error)                  ! each a scale: its attributes CLASS and NAME
call f%set_scale('/lat', error)
call f%set_scale('/lon', error, name='longitude')
call f%write('/temperature', temperature, error)  ! temperature(lon, lat, time): the fastest first
call f%attach_scales('/temperature', ['/lon ', '/lat ', '/time'], error)
!endregion scales
call f%close(error)
call f%open('climate.h5', error)
block
!region read
character(:), allocatable :: list(:)

call f%scales('/temperature', list, error)        ! the scales of each dimension, the fastest first
call f%read_allocatable('/lon', name, error, attribute='NAME')   ! the name given to the scale
!endregion read
print '(A,3(1X,A),A,A)', 'the scales of /temperature:', (trim(list(i)), i=1, size(list)), '; /lon is named ', name
endblock
call f%close(error)
if (error%failed()) error stop error%message
endprogram g_ecosystem
!run g_ecosystem g_ecosystem
