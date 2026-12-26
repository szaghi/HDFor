type(hdf5_info)           :: about
character(:), allocatable :: list(:)
call f%visit('/', list, error)                   ! every object once, depth first, by name
call f%info('/a/packed', about, error)           ! its kind, layout, filters, storage...
