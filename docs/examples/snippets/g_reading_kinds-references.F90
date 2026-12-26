character(:), allocatable :: targets(:)
type(hdf5_region), allocatable :: regions(:)
call f%read_references('/selected', targets, error)              ! the paths of the datasets
call f%read_regions('/probes', regions, error)                   ! regions(1)%path, regions(1)%start(:,1), ...
