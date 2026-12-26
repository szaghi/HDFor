!< HDFor guide, Links and other files: soft and external links, raw data in another file, a virtual dataset, a link
!< followed back.
program g_elsewhere
use hdfor, only : hdf5_error, hdf5_file, hdf5_region
use penf, only : I8P, R8P
implicit none
type(hdf5_file)           :: f, g          !< The files.
type(hdf5_error)          :: error         !< The error.
real(R8P)                 :: p(4,4) = 1._R8P !< A field.
real(R8P)                 :: day(100,24)   !< A day of hourly temperatures, at 100 stations.
real(R8P)                 :: samples(1000) !< Samples of a probe.
real(R8P), allocatable    :: week(:,:)     !< The virtual dataset, read.
real(R8P), allocatable    :: raw(:)        !< The raw data, read back.
character(:), allocatable :: target        !< Where a link leads.
integer                   :: i             !< Counter.

samples = [(real(i, R8P), i=1, 1000)]
call g%create('mesh.h5', error)
call g%write('/grid', [0._R8P, 1._R8P], error)
call g%close(error)
day = 20._R8P
call g%create('day2.h5', error)
call g%write('/t', day + 1._R8P, error)
call g%close(error)

call f%create('elsewhere.h5', error)
call f%write('/steps/step_200/pressure', p, error)
call f%write('/day1/t', day, error)
!region soft
call f%link('/latest/pressure', '/steps/step_200/pressure', error)
!endregion soft
!region external
call f%link('/mesh', '/grid', error, file='mesh.h5')
!endregion external
block
!region elsewhere
type(hdf5_region) :: sources(2), places(2)
call f%write('/raw', samples, error, external='samples.bin')  ! the array, raw, little-endian, in samples.bin
sources(1)%path = '/day1/t'                                   ! a box of each source, and where it is seen
sources(1)%start = reshape([1_I8P, 1_I8P], [2, 1])
sources(1)%count = reshape([100_I8P, 24_I8P], [2, 1])
places(1)%start = reshape([1_I8P, 1_I8P], [2, 1])
places(1)%count = reshape([100_I8P, 24_I8P], [2, 1])
sources(2) = sources(1)
sources(2)%path = '/t'                                        ! of another file
places(2)%start = reshape([1_I8P, 25_I8P], [2, 1])
places(2)%count = reshape([100_I8P, 24_I8P], [2, 1])
call f%virtual('/week', 0._R8P, [100_I8P, 48_I8P], sources, places, error, files=[character(8) :: '', 'day2.h5'])
!endregion elsewhere
endblock
call f%close(error)

call f%open('elsewhere.h5', error)
!region target
call f%link_target('/latest/pressure', target, error)   ! the path it stands for
!endregion target
print '(A,A)', '/latest/pressure leads to ', target
call f%read_allocatable('/week', week, error)
call f%read_allocatable('/raw', raw, error)
print '(A,2(I0,1X),A,2F6.1)', '/week: ', shape(week), ', hours 1 and 48 at ', week(1,1), week(1,48)
print '(A,I0,A,F7.1)', '/raw, from samples.bin: ', size(raw), ' samples, the last ', raw(1000)
call f%close(error)
if (error%failed()) error stop error%message
endprogram g_elsewhere
!run g_elsewhere g_elsewhere
