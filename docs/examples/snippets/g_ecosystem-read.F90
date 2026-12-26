character(:), allocatable :: list(:)

call f%scales('/temperature', list, error)        ! the scales of each dimension, the fastest first
call f%read_allocatable('/lon', name, error, attribute='NAME')   ! the name given to the scale
