character(:), allocatable :: names(:)
real(R8P), allocatable :: energy(:), v(:,:)
call f%members('/particles', names, error)                          ! its members, those inside as paths
call f%read_allocatable('/particles', energy, error, member='energy')
call f%read_allocatable('/particles', v, error, member='v')         ! an array of 3 a row: v(3, rows)
